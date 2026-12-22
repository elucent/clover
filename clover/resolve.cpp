#include "clover/resolve.h"
#include "clover/ast.h"
#include "clover/lex.h"
#include "clover/limits.h"
#include "clover/intrinsic.h"
#include "clover/scope.h"
#include "util/config.h"

namespace clover {
    bool isTypeExpression(AST ast, MayInstantiateTag mayInstantiate) {
        switch (ast.kind()) {
            case ASTKind::FunType:
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::ArrayType:
            case ASTKind::SliceType:
            case ASTKind::PtrType:
            case ASTKind::OwnType:
            case ASTKind::UninitType:
            case ASTKind::TupleType:
            case ASTKind::TypeField:
            case ASTKind::GenericInst:
                return true;
            case ASTKind::Projection:
            case ASTKind::ResolvedGenericType:
                return mayInstantiate == MayInstantiate;
            default:
                return false;
        }
    }

    inline bool isParameterName(AST ast) {
        return isIdentifier(ast) || (ast.kind() == ASTKind::Splat && isIdentifier(ast.child(0)));
    }

    Symbol parameterName(AST ast) {
        if (ast.kind() == ASTKind::Splat)
            ast = ast.child(0);
        assert(isIdentifier(ast));
        return ast.symbol();
    }

    struct LateUse {
        ScopeIndex scope;
        NodeIndex node;

        inline LateUse(ScopeIndex scope_in, NodeIndex node_in):
            scope(scope_in), node(node_in) {}
    };

    struct ResolutionContext {
        struct TypeDecl {
            Scope* scope;
            vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>, 8>* discoveredTypeParameters;
            vec<TypeIndex>* instantiatedTypes;
            bool isReallyFunction;
        };

        vec<LateUse, 8> lateUses;
        vec<NodeIndex, 8> addressOfs;
        vec<NodeIndex, 8> assignments;
        vec<pair<NodeIndex, NodeIndex>, 8> splats;
        vec<NodeIndex, 8> functionUses;
        vec<TypeDecl> typeDecls;

        void enterTypeDecl(Scope* scope, vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>, 8>* discoveredTypeParameters, vec<TypeIndex>* instantiatedTypes) {
            typeDecls.push({ scope, discoveredTypeParameters, instantiatedTypes, false });
        }

        void leaveTypeDecl() {
            typeDecls.pop();
        }

        Symbol reportTypeParameter(Type type, IndexPair<u32, u32> origin) {
            assert(isInTypeDecl());
            auto& params = typeDecls.back().discoveredTypeParameters;
            assert(params);
            array<i8, 64> buffer;
            auto var = prints(buffer, "__T", typeDecls.back().scope->index, "_", params->size());
            auto name = type.types->compilation->sym(var);
            params->push({ name, type.index, origin });
            return name;
        }

        void reportGenericField(ChangePosition change, Type type) {
            if (isInTypeDecl()) {
                Module* module = change.ast.module;

                auto& params = typeDecls.back().discoveredTypeParameters;
                assert(params);
                vec<IndexedAST> paramNodes;
                forEachTypeParameter(type, [&](Type type) {
                    Symbol name = reportTypeParameter(type, change.origin());
                    assert(name != InvalidSymbol);
                    paramNodes.push(module->add(ASTKind::Ident, Identifier(name)).positionless());
                });
                change.replaceWith(module->add(ASTKind::GenericInst, change.origin(), InvalidScope, InvalidType, change.indexedCurrent(), paramNodes));
            }
        }

        void reportSplat(AST parent, AST splat) {
            splats.push({ parent.node, splat.node });
        }

        bool isInTypeDecl() const {
            return typeDecls.size() > 0;
        }

        bool inFunctionSignature() const {
            for (i64 i = i64(typeDecls.size()) - 1; i >= 0; i --)
                if (typeDecls[i].isReallyFunction)
                    return true;
            return false;
        }

        void reportAddressOf(NodeIndex node) {
            addressOfs.push(node);
        }

        void reportAssignment(NodeIndex node) {
            assignments.push(node);
        }

        void reportFunctionUse(NodeIndex parent) {
            functionUses.push(parent);
        }

        void use(ScopeIndex scope, NodeIndex node) {
            lateUses.push(LateUse(scope, node));
        }
    };

    enum Expectation {
        ExpectType,
        ExpectValue
    };

    AST resolve(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, maybe<AST> parent, AST ast, Expectation expectation);

    inline ALWAYSINLINE AST resolveChild(Module* module, ResolutionContext& ctx, RefTraits refTraits, AST ast, u32 i, Expectation expectation) {
        ast.setChild(i, resolve(module, ctx, refTraits, ast.scope(), some<AST>(ast), ast.child(i), expectation));
        return ast.child(i);
    }

    struct InstantiationContext {
        GenericType* genericType;
        const_slice<TypeIndex> typeParameters;
        const TypesKey* typesKey;
        TypeIndex inst;
    };

    struct PossiblyGenericType {
        TypeIndex typeIndex;
        u32 generic;

        inline PossiblyGenericType(TypeIndex type_in):
            typeIndex(type_in), generic(0) {}
        inline PossiblyGenericType(Type type_in):
            PossiblyGenericType(type_in.index) {}
        inline PossiblyGenericType(Module* module, GenericType* genericType):
            typeIndex(InvalidType), generic(module->genericTypeIndex(genericType)) {}

        inline bool isType() const {
            return typeIndex != InvalidType;
        }

        inline Type type(TypeSystem* types) const {
            assert(isType());
            return types->get(typeIndex);
        }

        inline Type type(Module* module) const { return type(module->types); }

        inline GenericType* genericType(Module* module) const {
            assert(!isType());
            return module->genericTypes[generic];
        }
    };

    PossiblyGenericType resolveTypeForDecl(Module* module, ResolutionContext& ctx, RefTraits refTraits, AST ast, InstantiationContext* inst = nullptr);

    Type instantiate(GenericType* genericType, const_slice<TypeIndex> parameters, vec<TypeIndex>* instantiatedTypes, ResolutionContext& ctx) {
        Module* module = genericType->module;

        TypesKey key = TypesKey::withLength(parameters.size());
        for (u32 i = 0; i < parameters.size(); i ++)
            key.setParameterType(i, parameters[i]);
        key.computeHash();
        if (genericType->instantiations) {
            auto it = genericType->instantiations->find(key);
            if (it != genericType->instantiations->end())
                return module->type(it->value.type);
        }

        // if UNLIKELY(config::verboseInstantiation)
        //     println("[TYPE]\tInstantiating type ", module->str(genericType->name), TypesKeyLogger { module->types, key });

        if (!genericType->instantiations)
            genericType->instantiations = new map<TypesKey, TypeInstantiation>();

        AST originalDecl = genericType->module->node(genericType->decl);
        ClonedAST inst = module->clone(originalDecl);
        switch (inst.kind()) {
            case ASTKind::GenericNamedDecl:
                inst.setKind(ASTKind::NamedDecl);
                break;
            case ASTKind::GenericStructDecl:
                inst.setKind(ASTKind::StructDecl);
                break;
            case ASTKind::GenericUnionDecl:
                inst.setKind(ASTKind::UnionDecl);
                break;
            default:
                unreachable("Expected a generic declaration, found ", inst);
        }
        inst.setChild(0, module->add(ASTKind::Ident, Identifier(genericType->name)));
        genericType->instantiations->put(key, { InvalidType, inst.node });

        Scope* instScope = module->addScope(ScopeKind::Type, inst.node, originalDecl.scope());
        inst.setScope(instScope);
        AST params = inst.child(1);
        assert(parameters.size() == params.arity());
        for (const auto& [i, p] : enumerate(params)) {
            AST param = p;
            assert(param.kind() == ASTKind::AliasDecl);
            assert(isIdentifier(param.child(0)));
            Symbol name = param.child(0).symbol();
            instScope->add(VariableKind::Type, param, parameters[i], name);
            param.setType(parameters[i]);
        }
        for (u32 i = 2; i < inst.arity(); i ++)
            computeScopes(module, instScope, inst.child(i));

        InstantiationContext instCtx;
        instCtx.genericType = genericType;
        instCtx.typeParameters = parameters;
        instCtx.typesKey = &key;
        auto result = resolveTypeForDecl(module, ctx, NoRefTraits, inst, &instCtx);
        assert(result.isType());
        auto resultType = result.type(module);

        if UNLIKELY(config::verboseInstantiation)
            println("[TYPE]\tInstantiated type ", module->str(genericType->name), TypesKeyLogger { module->types, key }, " to ", resultType);

        if (!resultType.isConcrete() && instantiatedTypes)
            instantiatedTypes->push(resultType.index);

        if UNLIKELY(config::printResolvedTree)
            println(Multiline(inst));

        inst.setChild(0, module->add(ASTKind::Missing));
        originalDecl.setChild(0, module->add(ASTKind::Then, originalDecl.origin(), InvalidScope, InvalidType, originalDecl.indexedChild(0), inst));
        return resultType;
    }

    Type instantiate(GenericType* genericType, vec<TypeIndex>* instantiatedTypes, ResolutionContext& ctx) {
        if (genericType->placeholder != InvalidType)
            return genericType->module->type(genericType->placeholder);
        vec<TypeIndex> vars;
        AST ast = genericType->module->node(genericType->parameterList);
        for (AST child : ast)
            vars.push(genericType->module->varType().index);
        return instantiate(genericType, vars, instantiatedTypes, ctx);
    }

    AST getNode(ChangePosition pos) {
        return pos.current();
    }

    AST getNode(AST ast) {
        return ast;
    }

    template<typename Node, typename... Args>
    Type instantiate(ResolutionContext& ctx, Node changePos, Args... parameters) {
        AST ast = getNode(changePos);
        switch (ast.kind()) {
            case ASTKind::ResolvedGenericType: {
                GenericType* generic = ast.genericType();
                Type result = instantiate(generic, parameters..., ctx.isInTypeDecl() ? ctx.typeDecls.back().instantiatedTypes : nullptr, ctx);
                if constexpr (isSame<Node, ChangePosition> && sizeof...(parameters) == 0) {
                    if (generic->placeholder != InvalidType)
                        changePos.replaceWith(ast.module->add(ASTKind::GenericInst, changePos.origin(), changePos.ast.scope(), result));
                    else if (changePos.ast.kind() != ASTKind::GenericInst)
                        ctx.reportGenericField(changePos, result);
                }
                return result;
            }
            case ASTKind::Projection: {
                AST base = ast;
                vec<Symbol> path;
                vec<u32> pathPositions;
                AST baseParent = base;
                while (base.kind() == ASTKind::Projection) {
                    assert(isIdentifier(base.child(1)));
                    path.push(base.child(1).symbol()), pathPositions.push(base.indexedChild(1).first), baseParent = base, base = base.child(0);
                }
                assert(base.kind() == ASTKind::ResolvedGenericType);
                GenericType* generic = base.genericType();
                Type inst = expand(instantiate(generic, parameters..., ctx.isInTypeDecl() ? ctx.typeDecls.back().instantiatedTypes : nullptr, ctx));
                assert(inst);
                if constexpr (isSame<Node, ChangePosition> && sizeof...(parameters) == 0) {
                    ChangePosition basePos = baseParent.node == ast.node ? changePos : ChangePosition { baseParent, 0 };
                    if (generic->placeholder != InvalidType)
                        basePos.replaceWith(ast.module->add(ASTKind::GenericInst, ast.origin(), ast.scope(), inst));
                    else if (changePos.ast.kind() != ASTKind::GenericInst)
                        ctx.reportGenericField(basePos, inst);
                }

                Scope* scope = getScope(inst);
                assert(scope);
                while (path.size()) {
                    Symbol field = path.pop();
                    u32 pos = pathPositions.pop();
                    auto result = scope->findLocal(field);
                    if (!result) {
                        auto decl = generic->module->node(generic->decl);
                        error(scope->module, IndexPair { pos, pos }, "Couldn't resolve field '", scope->module->str(field), "' within type ", inst)
                            .note(generic->module, span(decl.childOrigin(0), decl.childOrigin(1)), generic, " declared here.");
                        break;
                    }
                    VariableInfo info;
                    if (result.isGlobal())
                        info = scope->module->globals[result.index];
                    else
                        info = scope->function->locals[result.index];

                    if (info.kind != VariableKind::Type) {
                        error(scope->module, IndexPair { pos, pos }, "Expected a type expression here, but member '", scope->module->str(field), "' within type ", inst, " is not a type.");
                        break;
                    }

                    inst = scope->module->type(info.type);
                    if (path.size())
                        scope = getScope(inst);
                }
                // println("Instantiated generic ", ast, " to ", inst);
                return inst;
            }
            default:
                unreachable("Can't instantiate non-generic-type expression ", ast);
        }
    }

    Type instantiateType(AST ast) {
        // We only want to do this from later phases.
        ResolutionContext ctx;
        return instantiate(ctx, ast);
    }

    Type evaluateType(Module* module, ResolutionContext& ctx, Scope* scope, AST ast, ChangePosition changePos, MayInstantiateTag mayInstantiate) {
        switch (ast.kind()) {
            case ASTKind::Typename: {
                Type type = expand(module->type(ast.varInfo(scope->function).type));
                ast.varInfo(scope->function).type = type.index;
                return type;
            }
            case ASTKind::GlobalTypename: {
                Type type = expand(module->type(ast.varInfo().type));
                ast.varInfo().type = type.index;
                return type;
            }
            case ASTKind::AliasDecl:
            case ASTKind::NamedDecl:
            case ASTKind::NamedCaseDecl:
            case ASTKind::StructDecl:
            case ASTKind::StructCaseDecl:
            case ASTKind::UnionDecl:
            case ASTKind::UnionCaseDecl:
                assert(ast.type());
                return ast.type();
            case ASTKind::PtrType:
            case ASTKind::OwnType:
            case ASTKind::UninitType:
            case ASTKind::FunType:
            case ASTKind::ArrayType:
            case ASTKind::SliceType:
            case ASTKind::TupleType:
            case ASTKind::TypeField:
            case ASTKind::GenericInst:
                assert(ast.type());
                return ast.type();
            case ASTKind::ResolvedGenericType:
                if (mayInstantiate == ForbidInstantiation) {
                    error(module, changePos, "Generic type '", snippet(changePos), "' is not allowed to be implicitly instantiated here.");
                    return module->voidType();
                }
                if (ast.genericType()->placeholder != InvalidType)
                    return module->type(ast.genericType()->placeholder);
                return instantiate(ctx, changePos);
            case ASTKind::Projection:
                if (mayInstantiate == ForbidInstantiation) {
                    while (ast.child(0).kind() == ASTKind::Projection)
                        ast = ast.child(0);
                    error(module, changePos, "Generic type '", snippet(ast, 0), "' is not allowed to be implicitly instantiated here.");
                    return module->voidType();
                }
                return instantiate(ctx, changePos);
            default:
                unreachable("Can't evaluate non-type expression ", ast);
        }
    }

    inline bool isCaseDecl(ASTKind kind) {
        switch (kind) {
            case ASTKind::StructCaseDecl:
            case ASTKind::NamedCaseDecl:
            case ASTKind::UnionCaseDecl:
                return true;
            default:
                return false;
        }
    }

    inline bool isGenericTypeDecl(ASTKind kind) {
        switch (kind) {
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl:
            case ASTKind::GenericNamedDecl:
                return true;
            default:
                return false;
        }
    }

    struct TypeDeclScope {
        ResolutionContext& ctx;
        bool isCase;
        inline TypeDeclScope(ResolutionContext& ctx_in, AST decl, vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>>& discoveredTypeParameters, vec<TypeIndex>& instantiatedTypes, vec<pair<NodeIndex, i32>>& recursiveRefs, Symbol activeType):
            ctx(ctx_in), isCase(isCaseDecl(decl.kind())) {
            if (!isCase)
                ctx.enterTypeDecl(decl.scope(), &discoveredTypeParameters, isGenericTypeDecl(decl.kind()) || ctx.inFunctionSignature() ? nullptr : &instantiatedTypes);
        }

        inline ~TypeDeclScope() {
            if (!isCase)
                ctx.leaveTypeDecl();
        }
    };

    AST combineTypeParameterLists(Module* module, AST existing, vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>>& typeParameters) {
        vec<AST> paramNodes;
        if (!existing.missing()) {
            assert(existing.kind() == ASTKind::Tuple);
            for (AST child : existing)
                paramNodes.push(child);
        }
        if (typeParameters.size() == 0)
            return existing;
        for (const auto [k, t, o] : typeParameters)
            paramNodes.push(module->add(ASTKind::AliasDecl, o, InvalidScope, InvalidType, module->add(ASTKind::Ident, Identifier(k)).withOrigin(o), Missing, Missing));
        return module->add(ASTKind::Tuple, existing.origin(), paramNodes);
    }

    GenericType* genericTypeForDecl(AST ast) {
        AST chain = ast.child(0);
        if (chain.kind() == ASTKind::ResolvedGenericType)
            return chain.genericType();
        if (chain.child(0).kind() == ASTKind::ResolvedGenericType)
            return chain.child(0).genericType();
        Type type = expand(chain.child(1).type());
        switch (type.kind()) {
            case TypeKind::Struct:
                return type.asStruct().genericOrigin();
            case TypeKind::Named:
                return type.asNamed().genericOrigin();
            case TypeKind::Union:
                return type.asUnion().genericOrigin();
            default:
                unreachable("Not a generic type kind.");
        }
    }

    void unresolveTypeDecl(Module* module, Scope* scope, ChangePosition changePos, TypeIndex placeholder, vec<IndexedAST>& paramNodes) {
        AST ast = changePos.current();
        switch (ast.kind()) {
            case ASTKind::Local:
                changePos.replaceWith(module->add(ASTKind::Ident, Identifier(scope->function->locals[ast.variable()].name)));
                break;
            case ASTKind::Global:
                changePos.replaceWith(module->add(ASTKind::Ident, Identifier(module->globals[ast.variable()].name)));
                break;
            case ASTKind::Typename: {
                const auto& info = scope->function->locals[ast.variable()];
                changePos.replaceWith(module->add(ASTKind::Ident, Identifier(info.name)));
                if (info.type == placeholder && paramNodes.size())
                    changePos.replaceWith(module->add(ASTKind::GenericInst, changePos.origin(), InvalidScope, InvalidType, changePos.indexedCurrent(), paramNodes));
                break;
            }
            case ASTKind::GlobalTypename: {
                const auto& info = module->globals[ast.variable()];
                changePos.replaceWith(module->add(ASTKind::Ident, Identifier(info.name)));
                if (info.type == placeholder && paramNodes.size())
                    changePos.replaceWith(module->add(ASTKind::GenericInst, changePos.origin(), InvalidScope, InvalidType, changePos.indexedCurrent(), paramNodes));
                break;
            }
            case ASTKind::Const:
            case ASTKind::GlobalConst:
                unreachable("We shouldn't have visited anything in a typedecl that can contain a constant.");
            case ASTKind::VarDecl:
            case ASTKind::NamedCaseDecl:
            case ASTKind::StructCaseDecl:
            case ASTKind::UnionCaseDecl:
                if (!ast.isLeaf()) for (u32 i : indices(ast))
                    unresolveTypeDecl(module, ast.scope(), { ast, i }, placeholder, paramNodes);
                break;
            case ASTKind::ResolvedFunction:
            case ASTKind::ResolvedOverloads:
            case ASTKind::ResolvedNamespace:
            case ASTKind::ResolvedGenericType:
                break; // Can we just leave these be? I'm really not sure.
            default:
                if (isTypeExpression(ast, MayInstantiate)) {
                    assert(!ast.isLeaf());
                    for (u32 i : indices(ast))
                        unresolveTypeDecl(module, scope, { ast, i }, placeholder, paramNodes);
                }
                break;
        }
    }

    void addTypeParametersToExistingGeneric(Module* module, AST ast, Symbol name, vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>>& discoveredTypeParameters, TypeIndex placeholder) {
        vec<IndexedAST> paramNodes, paramVars;
        for (u32 i = 0; i < ast.child(1).arity(); i ++)
            paramNodes.push(ast.child(1).indexedChild(i));
        for (auto p : discoveredTypeParameters)
            paramNodes.push(module->add(ASTKind::AliasDecl, p.third, InvalidScope, p.second, module->add(ASTKind::Ident, Identifier(p.first)).withOrigin(p.third), Missing, Missing).reconstituteOrigin());
        for (IndexedAST child : paramNodes)
            paramVars.push(child.indexedChild(0));
        ast.setChild(1, module->add(ASTKind::Tuple, ast.origin(), InvalidScope, InvalidType, paramNodes));
        ast.setType(InvalidType); // We don't want to mistakenly cache the placeholder.

        for (u32 i = 2; i < ast.arity(); i ++)
            unresolveTypeDecl(module, ast.scope(), { ast, i }, placeholder, paramVars);
        GenericType* genericType = genericTypeForDecl(ast);
        genericType->parameterList = ast.child(1).node;
    }

    void markGenericCaseScopes(AST ast) {
        for (AST child : ast.children(2)) switch (child.kind()) {
            case ASTKind::NamedCaseDecl:
            case ASTKind::StructCaseDecl: {
                child.scope()->isGenericTypeCase = true;
                auto entry = ast.scope()->findLocal(child.child(0).symbol());
                entry.info().kind = VariableKind::Projection;
                entry.info().decl = child.node;
                entry.info().name = child.child(0).symbol();
                break;
            }
            case ASTKind::UnionCaseDecl: {
                child.scope()->isGenericTypeCase = true;
                auto entry = ast.scope()->findLocal(child.child(0).symbol());
                entry.info().kind = VariableKind::Projection;
                entry.info().decl = child.node;
                entry.info().name = child.child(0).symbol();
                markGenericCaseScopes(child);
                break;
            }
            default:
                break;
        }
    }

    GenericType* addTypeParametersToNonGeneric(Module* module, AST ast, Symbol name, vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>>& discoveredTypeParameters, TypeIndex placeholder, ASTKind genericKind) {
        vec<IndexedAST> paramNodes, paramVars;
        ast.scope()->kind = ScopeKind::GenericType;
        for (auto p : discoveredTypeParameters) {
            paramVars.push(module->add(ASTKind::Ident, Identifier(p.first)).withOrigin(p.third));
            paramNodes.push(module->add(ASTKind::AliasDecl, p.third, ast.scope(), p.second, paramVars.back(), Missing, Missing).reconstituteOrigin());
        }
        ast.setChild(1, module->add(ASTKind::Tuple, ast.origin(), ast.scope(), InvalidType, paramNodes));
        ast.setType(InvalidType); // We don't want to mistakenly cache the placeholder.

        for (u32 i = 2; i < ast.arity(); i ++)
            unresolveTypeDecl(module, ast.scope(), { ast, i }, placeholder, paramVars);

        if (genericKind == ASTKind::GenericUnionDecl)
            markGenericCaseScopes(ast);

        // We need to make a new GenericType instance.
        auto entry = ast.scope()->find(name);
        entry.info().kind = VariableKind::GenericType;
        GenericType* genericType = module->addGenericType(name, ast, ast.scope()->parent);
        entry.info().genericTypeIndex = module->genericTypeIndex(genericType);
        ast.setChild(0, module->add(ASTKind::ResolvedGenericType, genericType));
        ast.setKind(genericKind);
        return genericType;
    }

    PossiblyGenericType resolveTypeForDecl(Module* module, ResolutionContext& ctx, RefTraits refTraits, AST ast, InstantiationContext* inst) {
        if (ast.type())
            return ast.type();

        vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>> discoveredTypeParameters;
        vec<TypeIndex> instantiatedTypes;
        vec<pair<NodeIndex, i32>> recursiveRefs;

        Symbol name;
        switch (ast.kind()) {
            case ASTKind::GenericNamedDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl:
                name = genericTypeForDecl(ast)->name;
                break;
            default:
                name = ast.child(0).symbol();
                break;
        }
        TypeDeclScope scope(ctx, ast, discoveredTypeParameters, instantiatedTypes, recursiveRefs, name);

        switch (ast.kind()) {
            case ASTKind::AliasDecl:
                resolveChild(module, ctx, refTraits, ast, 2, ExpectType);
                if (ast.child(2).kind() == ASTKind::Error)
                    return module->voidType();
                else if (ast.child(2).missing()) {
                    error(module, { ast }, "Missing initial assignment in alias declaration.");
                    return module->voidType();
                } else if (!isTypeExpression(ast.child(2), MayInstantiate)) {
                    error(module, { ast, 2 }, "Expected type expression in alias declaration, found '", snippet(ast, 2), "'.");
                    return module->voidType();
                }
                ast.setType(evaluateType(module, ctx, ast.scope(), ast.child(2), { ast, 2 }, ForbidInstantiation));
                resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                return ast.type();
            case ASTKind::NamedDecl:
            case ASTKind::NamedCaseDecl: {
                auto sym = ast.child(0).symbol();
                Type placeholder = module->varType();
                ast.setType(placeholder);
                if (inst) {
                    auto it = inst->genericType->instantiations->find(*inst->typesKey);
                    assert(it != inst->genericType->instantiations->end());
                    it->value.type = placeholder.index;
                    assert(inst->genericType->placeholder == InvalidType);
                    inst->genericType->placeholder = placeholder.index;
                }
                AST child = resolveChild(module, ctx, refTraits, ast, 2, ExpectType);
                if (child.kind() == ASTKind::VarDecl) {
                    // We discovered we're a struct after resolving a confusing
                    // pointer decl, i.e. type Foo: i32 * x
                    // Note that for the below assertion, since we should only
                    // reach here after resolving a pointer decl, we should
                    // already have guaranteed the variable decl has a type.
                    // So we can assert instead of providing a non-fatal error.
                    assert(!child.child(0).missing());
                    Type type = child.type();
                    Symbol name = parameterName(child.child(1));
                    if (ast.kind() == ASTKind::NamedCaseDecl)
                        ast.setType(module->structType(sym, ast.scope(), Field(module->types, name, type), IsCase));
                    else if (inst) {
                        StructBuilder builder(module->types, sym, Field(module->types, name, type));
                        builder.addTypeParameters(inst->genericType, inst->typeParameters);
                        ast.setType(builder.build(module->types));
                    } else {
                        if (discoveredTypeParameters.size()) {
                            assert(ast.kind() != ASTKind::NamedCaseDecl);
                            ast.setKind(ASTKind::StructDecl);
                            return PossiblyGenericType(module, addTypeParametersToNonGeneric(module, ast, sym, discoveredTypeParameters, placeholder.index, ASTKind::GenericStructDecl));
                        }
                        ast.setType(module->structType(sym, ast.scope(), Field(module->types, name, type)));
                    }
                    ast.setKind(ast.kind() == ASTKind::NamedCaseDecl ? ASTKind::StructCaseDecl : ASTKind::StructDecl);
                } else {
                    if (ast.child(2).kind() == ASTKind::Error)
                        return module->voidType();
                    if (!ast.child(2).missing() && !isTypeExpression(ast.child(2), MayInstantiate)) {
                        error(module, { ast, 2 }, "Expected type expression in named type declaration, found '", snippet(ast, 2), "'.");
                        return module->voidType();
                    }
                    Type type = ast.child(2).missing() ? module->voidType() : evaluateType(module, ctx, ast.scope(), ast.child(2), { ast, 2 }, MayInstantiate);

                    if (discoveredTypeParameters.size() && ast.kind() != ASTKind::NamedCaseDecl)
                        return PossiblyGenericType(module, addTypeParametersToNonGeneric(module, ast, sym, discoveredTypeParameters, placeholder.index, ASTKind::GenericNamedDecl));

                    if (ast.kind() == ASTKind::NamedCaseDecl)
                        ast.setType(module->namedType(sym, ast.scope(), type, IsCase));
                    else if (inst)
                        ast.setType(module->namedType(sym, ast.scope(), type, inst->genericType, inst->typeParameters));
                    else
                        ast.setType(module->namedType(sym, ast.scope(), type));
                }
                auto entry = ast.scope()->find(ast.child(0).symbol());
                assert(entry);
                (entry.isGlobal() ? entry.scope->module->globals[entry.index] : entry.scope->function->locals[entry.index]).type = ast.type().index;
                assert(!placeholder.asVar().isEqual());
                placeholder.asVar().makeEqual(ast.type());
                if (inst)
                    inst->genericType->placeholder = InvalidType;
                // resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                return ast.type();
            }
            case ASTKind::StructDecl:
            case ASTKind::StructCaseDecl: {
                auto sym = ast.child(0).symbol();
                Type placeholder = module->varType();
                if (inst) {
                    auto it = inst->genericType->instantiations->find(*inst->typesKey);
                    assert(it != inst->genericType->instantiations->end());
                    it->value.type = placeholder.index;
                    assert(inst->genericType->placeholder == InvalidType);
                    inst->genericType->placeholder = placeholder.index;
                }
                ast.setType(placeholder);
                auto builder = StructBuilder(module->types, sym);
                builder.isCase = ast.kind() == ASTKind::StructCaseDecl;
                for (u32 i = 2; i < ast.arity(); i ++) {
                    AST member = resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                    assert(member.kind() != ASTKind::NamedCaseDecl && member.kind() != ASTKind::StructCaseDecl && member.kind() != ASTKind::UnionCaseDecl);
                    if (member.kind() == ASTKind::VarDecl) {
                        assert(!member.child(0).missing());
                        Type type = member.type();
                        Symbol name = parameterName(member.child(1));
                        builder.add(Field(module->types, name, type));
                    }
                }

                if (discoveredTypeParameters.size() && ast.kind() != ASTKind::StructCaseDecl)
                    return PossiblyGenericType(module, addTypeParametersToNonGeneric(module, ast, sym, discoveredTypeParameters, placeholder.index, ASTKind::GenericStructDecl));
                builder.add(ast.scope());
                if (inst) {
                    assert(!builder.isCase);
                    builder.addTypeParameters(inst->genericType, inst->typeParameters);
                }
                ast.setType(builder.build(module->types));
                auto entry = ast.scope()->find(ast.child(0).symbol());
                assert(entry);
                (entry.isGlobal() ? entry.scope->module->globals[entry.index] : entry.scope->function->locals[entry.index]).type = ast.type().index;
                assert(!placeholder.asVar().isEqual());
                placeholder.asVar().makeEqual(ast.type());
                if (inst)
                    inst->genericType->placeholder = InvalidType;
                // resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                return ast.type();
            }
            case ASTKind::UnionDecl:
            case ASTKind::UnionCaseDecl: {
                auto sym = ast.child(0).symbol();
                Type placeholder = module->varType();
                ast.setType(placeholder);
                if (inst) {
                    auto it = inst->genericType->instantiations->find(*inst->typesKey);
                    assert(it != inst->genericType->instantiations->end());
                    it->value.type = placeholder.index;
                    assert(inst->genericType->placeholder == InvalidType);
                    inst->genericType->placeholder = placeholder.index;
                }
                auto builder = UnionBuilder(module->types, sym);
                builder.isCase = ast.kind() == ASTKind::UnionCaseDecl;
                for (u32 i = 2; i < ast.arity(); i ++) {
                    AST member = resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                    assert(member.kind() == ASTKind::NamedCaseDecl || member.kind() == ASTKind::StructCaseDecl || member.kind() == ASTKind::UnionCaseDecl);
                    Type type = evaluateType(module, ctx, ast.scope(), ast.child(i), { ast, i }, MayInstantiate);
                    builder.add(type);
                }

                if (discoveredTypeParameters.size() && ast.kind() != ASTKind::UnionCaseDecl)
                    return PossiblyGenericType(module, addTypeParametersToNonGeneric(module, ast, sym, discoveredTypeParameters, placeholder.index, ASTKind::GenericUnionDecl));

                builder.add(ast.scope());
                if (inst) {
                    assert(!builder.isCase);
                    builder.addTypeParameters(inst->genericType, inst->typeParameters);
                }
                ast.setType(builder.build(module->types));
                auto entry = ast.scope()->find(ast.child(0).symbol());
                assert(entry);
                (entry.isGlobal() ? entry.scope->module->globals[entry.index] : entry.scope->function->locals[entry.index]).type = ast.type().index;
                assert(!placeholder.asVar().isEqual());
                placeholder.asVar().makeEqual(ast.type());
                if (inst)
                    inst->genericType->placeholder = InvalidType;
                // resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                return ast.type();
            }
            case ASTKind::GenericNamedDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl: {
                assert(!inst);
                GenericType* generic = genericTypeForDecl(ast);
                Type placeholder = module->varType();
                generic->placeholder = placeholder.index;
                ast.setType(placeholder);
                for (AST param : ast.child(1))
                    param.setType(Any);
                for (u32 i = 2; i < ast.arity(); i ++)
                    resolveChild(module, ctx, NoRefTraits, ast, i, ExpectType);
                if (discoveredTypeParameters.size())
                    addTypeParametersToExistingGeneric(module, ast, generic->name, discoveredTypeParameters, placeholder.index);
                else for (u32 i = 2; i < ast.arity(); i ++) {
                    vec<IndexedAST> paramNodes;
                    unresolveTypeDecl(module, ast.scope(), { ast, i }, placeholder.index, paramNodes);
                }
                if (ast.kind() == ASTKind::GenericUnionDecl)
                    markGenericCaseScopes(ast);
                generic->placeholder = InvalidType;
                return PossiblyGenericType(module, generic);
            }
            default:
                unreachable("Not a type decl.");
        }
    }

    AST rootNodeForCase(AST caseDecl) {
        assert(isCaseDecl(caseDecl.kind()));
        while (isCaseDecl(caseDecl.kind()))
            caseDecl = caseDecl.module->node(caseDecl.child(1).uintConst());
        assert(!isCaseDecl(caseDecl.kind()));
        return caseDecl;
    }

    void getPathToCaseFromRoot(AST caseDecl, vec<Symbol>& path) {
        // We want to avoid reversing the path unnecessarily, so we return the
        // path in reversed order.
        assert(isCaseDecl(caseDecl.kind()));
        while (isCaseDecl(caseDecl.kind())) {
            path.push(caseDecl.child(0).symbol());
            caseDecl = caseDecl.module->node(caseDecl.child(1).uintConst());
        }
        assert(!isCaseDecl(caseDecl.kind()));
    }

    IndexedAST resolvePossibleProjection(ResolutionContext& ctx, AST decl, AST parent) {
        Module* module = parent.module;
        if (isCaseDecl(decl.kind())) {
            AST root = rootNodeForCase(decl);
            if (isGenericTypeDecl(root.kind())) {
                // We need to set up a projection.
                vec<Symbol> path;
                getPathToCaseFromRoot(decl, path);
                IndexedAST result = module->add(ASTKind::ResolvedGenericType, genericTypeForDecl(root)).withOrigin(parent.origin());
                while (path.size())
                    result = module->add(ASTKind::Projection, parent.origin(), parent.scope(), InvalidType, result, module->add(ASTKind::Ident, Identifier(path.pop())).withOrigin(parent.origin())).reconstituteOrigin();
                return result;
            }
        }
        return IndexedAST();
    }

    AST resolveIdentifier(Module* module, ResolutionContext& ctx, Scope* scope, AST parent, AST ast, VariableHandle entry, Expectation expectation) {
        if (!entry) {
            if (expectation == ExpectType) {
                error(module, parent.origin(), "Undefined variable '", module->str(ast.symbol()), "'.");
                return module->add(ASTKind::Error).positionless();
            }
            assert(parent);
            ctx.use(scope->index, parent.node);
            return ast;
        }
        switch (entry.kind()) {
            case VariableKind::Projection: {
                Module* otherModule = entry.scope->module;
                AST decl = otherModule->node(entry.info().decl);
                if (auto type = resolvePossibleProjection(ctx, decl, parent))
                    return type;
                unreachable("Expected a generic type when resolving imported projection ", module->str(ast.symbol()));
            }
            case VariableKind::Type:
            case VariableKind::TypeParameter:
                if (entry.hasDecl()) {
                    AST decl = entry.decl();
                    if (auto type = resolvePossibleProjection(ctx, decl, parent))
                        return type;
                    if (decl.type()) {
                        // println("Set entry type for ", module->str(ast.symbol()), " declared at ", decl, " to ", module->type(entry.type()));
                        entry.setType(decl.type());
                    } else if (!isCaseDecl(decl.kind())) {
                        // We are the first thing reaching this type decl, so
                        // we need to resolve it. This might mean we discover
                        // it's actually generic! If this happens, we rely on
                        // the resolution of the type decl updating the kind
                        // of the scope entry.
                        resolve(module, ctx, NoRefTraits, scope, none<AST>(), decl, ExpectType);
                        if (entry.kind() == VariableKind::GenericType)
                            return module->add(ASTKind::ResolvedGenericType, entry.scope->module->genericTypes[entry.info().genericTypeIndex]);
                    }
                }
                if (entry.isGlobal())
                    return module->add(ASTKind::GlobalTypename, Global(entry.index()));
                else
                    return module->add(ASTKind::Typename, Local(entry.index()));
            case VariableKind::State:
            case VariableKind::Variable: {
                if (scope->function && entry.scope->function && entry.scope->function != scope->function) {
                    // The functions are different, so we need to capture this
                    // variable.
                    auto type = entry.info().type;

                    // If there are other functions between us and the
                    // defining function, those functions also need to capture
                    // this variable, and we need to capture it from them.
                    while (scope->kind != ScopeKind::Function)
                        scope = scope->parent;
                    vec<Scope*> functions;
                    functions.push(scope);
                    scope = scope->parent;
                    while (scope->function != entry.scope->function) {
                        while (scope->kind != ScopeKind::Function)
                            scope = scope->parent;
                        functions.push(scope);
                        scope = scope->parent;
                    }
                    for (i64 i = i64(functions.size()) - 1; i >= 0; i --) {
                        Scope* parent = i + 1 == functions.size() ? entry.scope : functions[i + 1];
                        auto index = parent == entry.scope ? entry.index() : parent->findLocal(ast.symbol()).index;
                        functions[i]->addCapture(module, ast, type, parent, index, ast.symbol());
                    }
                    scope = functions[0];
                    auto index = scope->findLocal(ast.symbol()).index;
                    for (u32 i = 0; i < scope->function->captures.size(); i ++)
                        if (scope->function->captures[i].index == index)
                            return module->add(ASTKind::Capture, Local(i));
                    unreachable("Should've matched against one of our function's captures.");
                }
                if (scope->function && scope->function->isCoroutine && entry.scope->function == scope->function) {
                    // Locals in a coroutine need to be made part of the closure record.
                    if (entry.kind() == VariableKind::State) {
                        for (u32 i = 0; i < scope->function->captures.size(); i ++)
                            if (scope->function->captures[i].index == entry.index())
                                return module->add(ASTKind::Capture, Local(i));
                        unreachable("Should've matched against one of our function's captures.");
                    }
                    entry.setKind(VariableKind::State);
                    scope->function->captures.push({ entry.index(), entry.info().type, false, true });
                    return module->add(ASTKind::Capture, Local(scope->function->captures.size() - 1));
                }
                assert(entry.kind() != VariableKind::State);
                if (entry.isGlobal())
                    return module->add(ASTKind::Global, Global(entry.index()));
                else
                    return module->add(ASTKind::Local, Local(entry.index()));
            }
            case VariableKind::Member:
                // Members don't need to be resolved, and actively shouldn't
                // be, since this complicates AST cloning during generic type
                // instantiation.
                return ast;
            case VariableKind::Constant: {
                if (entry.isGlobal() && !scope->function && entry.scope->module == module)
                    return module->add(ASTKind::GlobalConst, ConstId(module->globals[entry.index()].constantIndex));
                if (entry.scope->function == scope->function)
                    return module->add(ASTKind::Const, ConstId(scope->function->locals[entry.index()].constantIndex));

                // It's an external constant, so we need to close over it.
                VariableInfo info = entry.isGlobal() ? entry.scope->module->globals[entry.index()] : entry.scope->function->locals[entry.index()];
                scope->addConstantIndirect(module, parent, entry.scope, info.constantIndex, ast.symbol());
                auto reentry = scope->findLocal(ast.symbol());
                assert(reentry);
                return module->add(ASTKind::Const, ConstId(scope->function->locals[reentry.index].constantIndex));
            }
            case VariableKind::ConstFunction:
                unreachable("TODO: Implement constant functions.");

            case VariableKind::Function: {
                ctx.reportFunctionUse(parent.node);
                return module->add(ASTKind::ResolvedFunction, entry.scope->module->functions[entry.info().functionIndex]);
            }
            case VariableKind::OverloadedFunction:
                ctx.reportFunctionUse(parent.node);
                return module->add(ASTKind::ResolvedOverloads, entry.scope->module->overloads[entry.info().overloadsIndex]);

            case VariableKind::Namespace: {
                const VariableInfo& info = entry.isGlobal()
                    ? entry.scope->module->globals[entry.index()]
                    : entry.scope->function->locals[entry.index()];
                Namespace* ns = entry.scope->module->namespaces[info.namespaceIndex];
                return module->add(ASTKind::ResolvedNamespace, ns);
            }

            case VariableKind::ThisAccess: {
                auto origin = parent.origin();
                auto access = module->add(ASTKind::GetField, origin, scope, InvalidType, module->add(ASTKind::Ident, Identifier(KeywordThis)).withOrigin(origin), ast.withOrigin(origin));
                return resolve(module, ctx, NoRefTraits, scope, some<AST>(parent), access, ExpectValue);
            }

            case VariableKind::GenericType: {
                const VariableInfo& info = entry.isGlobal()
                    ? entry.scope->module->globals[entry.index()]
                    : entry.scope->function->locals[entry.index()];
                GenericType* genericType = entry.scope->module->genericTypes[info.genericTypeIndex];
                return module->add(ASTKind::ResolvedGenericType, genericType);
            }

            default:
                return ast;
        }
        unreachable("Should have returned already.");
    }

    AST fixupAccessBase(Module* module, AST ast) {
        // This function recursively fixes up accessor chains to ensure mutable
        // access at the end refers back to the original object. In general, we
        // promote GetField and GetIndex nodes to EnsureAddrField and
        // EnsureAddrIndex in order to make sure we pass along the base
        // address. The exception to this case is that any GetField to an
        // AddrFields node, or any chain of GetFields nodes whose base is an
        // AddrFields, remains as a GetField, since we already materialized the
        // address in the intermediate tuple.

        // We do this for both mutable and immutable accesses, because even for
        // chained reads, it's better to avoid having intermediate products
        // with value semantics that we'll just need to eliminate later.

        // One exception to all of this that can't be handled during this phase
        // is swizzled field accesses. We don't know at this point if an access
        // like foo.xy will really turn into foo.(x, y) once we determine foo's
        // type. We handle this during the typechecking phase and are then
        // responsible for ensuring the path remains semantically correct.

        // Notably, we use EnsureAddrField and EnsureAddrIndex, not the normal
        // AddrField and AddrIndex forms. The semantics of these nodes are such
        // that they behave like AddrField and AddrIndex, *unless* the value
        // being accessed is itself a pointer, in which case they behave like
        // GetField and GetIndex. This is because if we have a field access,
        // and as an interstitial access in that chain we get a pointer value,
        // we are going to be loading/storing through that pointer - we no
        // longer want to point back to a subfield of the parent instance. So
        // we don't need to propagate its address through.

        switch (ast.kind()) {
            case ASTKind::GetField:
            case ASTKind::GetFields: {
                ast.setChild(0, fixupAccessBase(module, ast.child(0)));
                AST base = ast.child(0);
                if (base.kind() == ASTKind::AddrFields || base.kind() == ASTKind::AddrIndices || base.kind() == ASTKind::GetFields
                    || base.kind() == ASTKind::EnsureAddrFields || base.kind() == ASTKind::EnsureAddrIndices) {
                    // Per the aforementioned exception, if we are getting a
                    // field from a tuple of computed addresses, it's okay if
                    // we remain a GetField. Likewise, if our parent - which
                    // we just fixed up - remains a GetFields, then it must be
                    // getting a sub-tuple of an AddrFields or AddrIndices in
                    // its own right. In either of these cases, we leave the
                    // current node as it is.
                    return ast;
                }

                // Otherwise, we become an address-of.
                ast.setKind(ast.kind() == ASTKind::GetField ? ASTKind::EnsureAddrField : ASTKind::EnsureAddrFields);
                if (base.kind() == ASTKind::Capture)
                    ast.function()->markCaptureByRef(base.variable());
                return ast;
            }
            case ASTKind::GetIndex:
            case ASTKind::GetIndices: {
                ast.setChild(0, fixupAccessBase(module, ast.child(0)));

                // Because a variadic access always returns a tuple, which can
                // only be accessed by field and not by index, index getters
                // along the path have no exception and are always promoted to
                // address-of operations.
                ast.setKind(ast.kind() == ASTKind::GetIndex ? ASTKind::EnsureAddrIndex : ASTKind::EnsureAddrIndices);
                if (ast.child(0).kind() == ASTKind::Capture)
                    ast.function()->markCaptureByRef(ast.child(0).variable());
                return ast;
            }
            default:
                return ast;
        }
    }

    maybe<AST> resolveTypeField(Module* module, ResolutionContext& ctx, Scope* scope, IndexedAST base, IndexedAST child) {
        Type baseType = expand(evaluateType(module, ctx, scope, base, {}, ForbidInstantiation));

        // If the base type is an atom, it's possible this is in fact a field
        // or method access, and the type should be interpreted as a value. We
        // check for this here, and later when we would normally report an
        // error, we instead just return an empty optional which indicates to
        // the caller that we did not successfully resolve a type field.
        bool atom = isAtom(baseType);

        Scope* typeScope;
        switch (baseType.kind()) {
            case TypeKind::Named:
                typeScope = baseType.asNamed().scope();
                break;
            case TypeKind::Struct:
                typeScope = baseType.asStruct().scope();
                break;
            case TypeKind::Union:
                typeScope = baseType.asUnion().scope();
                break;
            default:
                unreachable("Tried to access field ", module->str(child.symbol()), " of non-named type ", baseType);
        }
        assert(isIdentifier(child));
        auto result = typeScope->findLocal(child.symbol());
        if (!result) {
            if (atom)
                return none<AST>();
            unreachable("Unknown field ", module->str(child.symbol()), " within type ", baseType);
        }

        VariableInfo info;
        if (result.isGlobal())
            info = typeScope->module->globals[result.index];
        else
            info = typeScope->function->locals[result.index];

        switch (info.kind) {
            case VariableKind::Type:
            case VariableKind::TypeParameter:
                return some<AST>(module->add(ASTKind::TypeField, span(child.origin(), base.origin()), scope, info.type, base, module->add(ASTKind::Field, FieldId(0)).withOrigin(child.origin())));
            case VariableKind::Constant: {
                if (result.isGlobal() && typeScope->module == module)
                    return some<AST>(module->add(ASTKind::GlobalConst, ConstId(info.constantIndex)));
                else if (scope->function && scope->function == typeScope->function)
                    return some<AST>(module->add(ASTKind::Const, ConstId(info.constantIndex)));
                else {
                    auto& importedConstants = scope->function ? scope->function->importedConstants : module->importedConstants;
                    auto it = importedConstants.find({ typeScope, info.constantIndex });
                    if (it != importedConstants.end())
                        return some<AST>(module->add(ASTKind::Const, ConstId(it->value)));

                    ConstInfo constInfo = (typeScope->function ? typeScope->function->constants : typeScope->module->globalConstants)[info.constantIndex];
                    auto& constants = scope->function ? scope->function->constants : module->globalConstants;
                    auto id = constants.size();
                    constants.push(constInfo);
                    importedConstants.put({ typeScope, info.constantIndex }, id);
                    return some<AST>(module->add(ASTKind::Const, ConstId(id)));
                }
            }
            case VariableKind::GenericType:
                return some<AST>(module->add(ASTKind::ResolvedGenericType, typeScope->module->genericTypes[info.genericTypeIndex]));
            default: {
                if (atom)
                    return none<AST>();
                unreachable("Can't access non-constant, non-type field ", module->str(child.symbol()), " from type ", baseType);
            }
        }
    }

    GenericType* getGenericType(AST ast) {
        switch (ast.kind()) {
            case ASTKind::ResolvedGenericType:
                return ast.genericType();
            case ASTKind::Projection:
                while (ast.kind() == ASTKind::Projection)
                    ast = ast.child(0);
                return getGenericType(ast);
            default:
                unreachable("Not a generic type.");
        }
    }

    AST resolveCall(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, AST call, Expectation expectation) {
        IndexedAST func;

        if (call.kind() == ASTKind::CallMethod) {
            resolveChild(module, ctx, refTraits, call, 1, expectation);
            IndexedAST base = call.indexedChild(1);

            if (base.kind() == ASTKind::ResolvedNamespace) {
                // This handles the case that we mistook a namespace access for
                // a method call, i.e. foo.bar(x). In this scenario, we resolve
                // the access from the namespace, then treat the call like a
                // non-method call and continue.
                if (!isIdentifier(call.child(0))) {
                    error(module, { call, 0 }, "Expected identifier in call expression.");
                    return module->add(ASTKind::Error);
                }
                type_assert(isIdentifier(call.child(0)));
                auto result = base.resolvedNamespace()->lookup(call.child(0).symbol());
                if (!result) {
                    error(module, { call, 0 }, "Namespace '", module->str(base.resolvedNamespace()->name()), "' has no member '", module->str(call.child(0).symbol()), "'.");
                    return module->add(ASTKind::Error);
                }
                type_assert(result);
                call.setChild(0, resolveIdentifier(module, ctx, scope, call, call.indexedChild(0), module->naturalize({ result.scope, result.index }), expectation));
                for (u32 i = 2; i < call.arity(); i ++)
                    call.setChild(i - 1, call.child(i));
                call.setArity(call.arity() - 1);
                call.setKind(ASTKind::Call);
                func = call.indexedChild(0);
            } else if (isGenericTypeExpression(base)) {
                // Projection.
                if (!isIdentifier(call.child(0))) {
                    error(module, { call, 0 }, "Expected identifier in generic type constructor.");
                    return module->add(ASTKind::Error);
                }
                u32 first = base.first, last = call.indexedChild(0).last;
                call.setChild(0, module->add(ASTKind::Projection, origin(first, last), call.scope(), InvalidType, base, call.indexedChild(0)));
                for (u32 i = 2; i < call.arity(); i ++)
                    call.setChild(i - 1, call.child(i));
                call.setArity(call.arity() - 1);
                call.setKind(ASTKind::Call);
                func = call.indexedChild(0);
            } else if (isTypeExpression(base, ForbidInstantiation) && call.kind() == ASTKind::CallMethod && isIdentifier(call.child(0))) {
                // This handles the case that we mistook a nested type
                // expression for a method call, i.e. Foo.Bar(x). In this
                // scenario, we turn the method name and base into a type, turn
                // the call into a normal call, then proceed.
                if (auto newAST = resolveTypeField(module, ctx, scope, base, call.indexedChild(0))) {
                    call.setChild(1, *newAST);
                    for (u32 i = 0; i < call.arity() - 1; i ++)
                        call.setChild(i, call.child(i + 1));
                    call.setArity(call.arity() - 1);
                    call.setKind(ASTKind::Call);
                    func = call.indexedChild(0);
                } else {
                    // If we failed to resolve the type field, either we just
                    // reported an error, or this is *actually* a method call
                    // on an atom type instance. In either case, we just
                    // continue with the remaining logic.
                }
            }
        }
        if (!func)
            func = resolveChild(module, ctx, refTraits, call, 0, expectation).reconstituteOrigin(call.childOrigin(0));
        for (u32 i = 1; i < call.arity(); i ++)
            resolveChild(module, ctx, NoRefTraits, call, i, expectation);

        if (func.kind() == ASTKind::GetField && isTypeExpression(func.child(1), ForbidInstantiation)) {
            // This handles cases like x.i32(i32)(). First, x.i32(i32) resolves itself to a "field access",
            // accessing i32(i32) from x. This is nonsensical, but if the parent of that expression is a
            // call, we reach this condition, and can transform it into the correct i32(i32)(x) constructor
            // that we want it to be.
            // We still have to consider if this is a function type or a constructor though, because of
            // cases like x.i32(i32)(i32)().
            assert(call.kind() == ASTKind::Call); // CallMethod shouldn't be able to call a GetField.
            AST base = func.child(0);
            func = func.indexedChild(1);
            vec<IndexedAST> otherArgs;
            for (u32 i = 1; i < call.arity(); i ++)
                otherArgs.push(call.indexedChild(i));
            call = module->add(ASTKind::CallMethod, call.origin(), call.scope(), InvalidType, func, base, otherArgs);

            // Fall through to further processing...
        }

        if (isGenericTypeExpression(func)) {
            // Must be a generic instantiation or constructor. We don't have to
            // worry about it being a function type, since a function type is
            // forbidden from returning an uninstantiated generic.

            GenericType* generic = getGenericType(func);

            if (call.arity() == 1) { // No arguments case. This means we must be a constructor, since generic types can't have no parameters.
                call.setKind(ASTKind::Construct);
                if (generic->placeholder != InvalidType)
                    call.setType(generic->placeholder);
                else
                    call.setType(instantiate(ctx, ChangePosition { call, 0 }));
                return call;
            }

            // Unlike for normal type expressions, we can't have a function
            // type occur here, so we don't need a special carve-out for method
            // calls.

            bool hasAnyNonType = false;
            vec<TypeIndex> types;
            for (u32 i = 1; i < call.arity(); i ++) {
                resolveChild(module, ctx, NoRefTraits, call, i, ExpectValue);
                if (isTypeExpression(call.child(i), MayInstantiate)) {
                    Type type = evaluateType(module, ctx, scope, call.child(i), { call, i }, MayInstantiate);
                    if (isAtom(type) && !ExpectType)
                        hasAnyNonType = true;
                    else
                        types.push(type.index);
                } else
                    hasAnyNonType = true;
            }
            u32 arity = generic->module->node(generic->parameterList).arity();
            if (types.size() < arity) {
                if (generic->placeholder != InvalidType)
                    call.setType(generic->placeholder);
                else if (types.size() == 0) {
                    assert(hasAnyNonType); // Should otherwise be impossible - this would imply no arguments of any kind, and we'd already have exited.
                    call.setType(instantiate(ctx, ChangePosition { call, 0 }));
                } else {
                    if (!hasAnyNonType) {
                        auto decl = generic->module->node(generic->decl);
                        error(module, call, "Not enough parameters for instantiation of generic type '", snippet(func), "'.")
                            .note(generic->module, span(decl.childOrigin(0), decl.childOrigin(1)), generic->module->str(generic->name), " declared with ", arity, " parameters here.")
                            .note(module, NoOrigin, "Alternatively, at least one non-type parameter is required to infer the remaining type arguments.");
                        return module->add(ASTKind::Error);
                    }
                    while (types.size() < arity)
                        types.push(module->varType().index);
                    call.setType(instantiate(ctx, ChangePosition { call, 0 }, types));
                }
            } else if (types.size() == arity) {
                if (generic->placeholder != InvalidType)
                    call.setType(generic->placeholder);
                else
                    call.setType(instantiate(ctx, ChangePosition { call, 0 }, types));
            } else {
                auto decl = generic->module->node(generic->decl);
                error(module, call, "Too many type parameters in instantiation of generic type '", snippet(func), "'.")
                    .note(generic->module, span(decl.childOrigin(0), decl.childOrigin(1)), generic->module->str(generic->name), " declared with ", arity, " parameters here.");
                return module->add(ASTKind::Error);
            }
            if (hasAnyNonType) {
                u32 nonTypeParameters = 1;
                for (u32 i = 1; i < call.arity(); i ++) {
                    if (!isTypeExpression(call.child(i), MayInstantiate))
                        call.setChild(nonTypeParameters ++, call.child(i));
                    else {
                        Type type = evaluateType(module, ctx, scope, call.child(i), { call, i }, MayInstantiate);
                        if (isAtom(type) && !ExpectType)
                            call.setChild(nonTypeParameters ++, call.child(i));
                    }
                }
                call.setArity(nonTypeParameters);
                call.setKind(ASTKind::Construct);
            } else
                call.setKind(ASTKind::GenericInst);
            return call;
        } else if (isTypeExpression(func, ForbidInstantiation)) {
            Type type = evaluateType(module, ctx, scope, func, {}, ForbidInstantiation);
            // Either a constructor or a function type. It's a function type if:
            //  - The call has one or more arguments, all of which are type expressions.
            //  - The call has zero arguments and we ExpectType.
            // Otherwise, it's a constructor.
            if (call.arity() == 1) { // No arguments case. Does not apply to methods - methods always have at least one argument.
                call.setKind(expectation == ExpectType ? ASTKind::FunType : ASTKind::Construct);
                if (call.kind() == ASTKind::FunType)
                    call.setType(module->funType(type));
                else
                    call.setType(type);
                return call;
            }

            if (call.kind() == ASTKind::CallMethod && call.arity() == 2) {
                // This is the case where we have x.foo(). We don't support UFCS for function types
                // (i.e. no i32.i32() for the i32(i32) function type), so this must be a constructor.
                call.setKind(ASTKind::Construct);
                call.setType(type);
                return call;
            }

            // Now we check if we have all type parameters, and consider ourselves a function type expression
            // if so. There's a weird bit of method-specific behavior here. Consider x.i32(i32)(). When we're
            // resolving the initial x.i32(i32), that seems kind of nonsensical - i32(x, i32). It is currently
            // invalid for a type parameter to occur in a constructor list generally. But we don't error right
            // away, because really, we want the parent expression to be seen as an i32(i32) constructor passed
            // x as a parameter. So, we skip over the first parameter for methods, and if the remaining args
            // would look like a function type, we actually turn ourselves into a GetField - and handle that for
            // Call at the start of this function.

            u32 firstArg = call.kind() == ASTKind::CallMethod ? 2 : 1;

            bool hasAnyNonType = false;
            vec<Type> types;
            for (u32 i = firstArg; i < call.arity(); i ++) {
                resolveChild(module, ctx, NoRefTraits, call, i, ExpectValue);
                if (isTypeExpression(call.child(i), ForbidInstantiation)) {
                    Type type = evaluateType(module, ctx, scope, call.child(i), {}, ForbidInstantiation);
                    if (type == Void) {
                        if (i != firstArg || call.arity() - firstArg > 1) {
                            error(module, { call, i }, "Void may only appear in a function type's parameters if it is the only parameter type.");
                            return module->add(ASTKind::Error);
                        }
                    } else
                        types.push(type);
                } else
                    hasAnyNonType = true;
            }
            if (hasAnyNonType) {
                call.setKind(ASTKind::Construct);
                call.setType(type);
                return call;
            }

            if (call.kind() == ASTKind::CallMethod) {
                // This is really a dirty hack. We should check for this more responsibly.
                vec<IndexedAST> funTypeArgs;
                for (u32 i = 2; i < call.arity(); i ++)
                    funTypeArgs.push(call.indexedChild(i));
                AST funType = module->add(ASTKind::FunType, call.origin(), scope, module->funType(type, types), func, funTypeArgs);
                call.setKind(ASTKind::GetField);
                call.setChild(0, call.child(1));
                call.setChild(1, funType);
                call.trimChildrenTo(2);
                return call;
            }

            FunctionBuilder funType(module->types, type);
            funType.addParameters(types);
            call.setKind(ASTKind::FunType);
            call.setType(module->funType(funType));
            return call;
        }

        return call;
    }

    bool checkArrayDimension(ChangePosition dim) {
        assert(dim.current().kind() == ASTKind::Unsigned);
        if (dim.current().uintConst() >= 0x100000000ull) {
            error(dim.ast.module, dim.indexedCurrent().origin(), "Array type dimension must be a positive 32-bit integer.");
            return false;
        }
        if (dim.current().uintConst() == 0) {
            error(dim.ast.module, dim.indexedCurrent().origin(), "Array type dimension must be greater than zero.");
            return false;
        }
        return true;
    }

    void gatherOperands(Module* module, AST ast, vec<IndexedAST>& operands, ASTKind op) {
        if (ast.child(0).kind() == op)
            gatherOperands(module, ast.child(0), operands, op);
        else
            operands.push(ast.indexedChild(0));
        if (ast.child(1).kind() == op)
            gatherOperands(module, ast.child(1), operands, op);
        else
            operands.push(ast.indexedChild(1));
    }

    AST reassociate(Module* module, AST ast, ASTKind op) {
        vec<IndexedAST> operands;
        gatherOperands(module, ast, operands, op);
        for (i64 i = i64(operands.size()) - 2; i >= 0; i --)
            operands[i] = module->add(op, span(operands[i].origin(), operands[i + 1].origin()), ast.scope(), InvalidType, operands[i], operands[i + 1]).reconstituteOrigin();
        return operands[0];
    }

    void findSplitPointForMethod(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, AST ast, AST& lhs, AST& splitPoint) {
        // This is a messy weird function that handles a specific case: if we
        // have a method-style function definition that returns a pointer type,
        // the associativity of the multiply/exponent operators can lead to us
        // having sort of a weirdly-shaped tree. For example,
        //
        //   i32* Foo*(i64).getInt()
        //
        // ...will parse to an AST like:
        //
        //   (* (* i32 Foo) (call_method getInt (tuple i64)))
        //
        // ...which isn't great for declaration purposes, because really, i32
        // and Foo are from totally separate terms, but after parsing they are
        // joined in the leftmost expression.
        //
        // To fix this, we have this function. Basically, we want to find the
        // "split point" where the return type must end. We greedily associate
        // type modifiers to the return type when possible. but in a case like
        // the above, we know lexically that "i32 * Foo" is not a valid type.
        // So we can "split" on that asterisk, and in the caller of this
        // function, hoist the "i32 *" part out, and move the "Foo" part in,
        // so we end up with an AST like:
        //
        //   (* i32 (call_method getInt (* Foo (tuple i64))))
        //
        // ...which we can easily feed into the normal stars resolution and
        // get a function declaration out.

        if (splitPoint)
            return;

        assert(ast.kind() == ASTKind::Stars);
        if (ast.child(0).kind() == ASTKind::Stars) {
            findSplitPointForMethod(module, ctx, refTraits, scope, ast.child(0), lhs, splitPoint);
        }

        switch (ast.child(1).kind()) {
            case ASTKind::Paren:
            case ASTKind::Tuple:
            case ASTKind::List:
                // These are valid suffixes, so this must not yet be the split
                // point.
                return;
            case ASTKind::Stars:
                // If our lhs only had valid suffixes, it's possible? We could
                // find more valid suffixes in the right subtree. Basically, we
                // want to continue in left-to-right order, which means
                // exploring the right hand side.
                findSplitPointForMethod(module, ctx, refTraits, scope, ast.child(1), lhs, splitPoint);
                return;
            case ASTKind::CallMethod:
                // If we find the method before finding a split point, we have
                // no work to do.
                return;
            default:
                // Otherwise, this is our splitting point. This term becomes
                // our rhs. The left subtree will be extracted into our lhs,
                // and this node will be replaced by its right subtree.
                lhs = resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (isTypeExpression(lhs, MayInstantiate)) {
                    // The presence of a type expression on the lhs indicates
                    // we do in fact have a declaration. So, we initialize the
                    // split point here.
                    splitPoint = ast;
                }
                return;
        }
    }

    AST resolveStars(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, AST ast, Expectation expectation) {
        AST methodCall;
        AST probe = ast.child(1);
        AST probeParent = ast;
        IndexedAST lhs;
        while (probe.kind() == ASTKind::Stars) {
            probeParent = probe;
            probe = probe.child(1);
        }
        if (probe.kind() == ASTKind::CallMethod) {
            methodCall = probe;
            bool sawSplittingPoint = false;
            AST splitPoint, left;
            findSplitPointForMethod(module, ctx, refTraits, scope, ast, left, splitPoint);

            if (splitPoint) {
                // We have some nontrivial work to do.
                lhs = splitPoint.indexedChild(0);
                IndexedAST right = splitPoint.indexedChild(1);
                vec<IndexedAST> extraChildren;
                for (u32 i = 2; i < probeParent.arity(); i ++)
                    extraChildren.push(probeParent.indexedChild(i));
                right = module->add(ASTKind::Stars, span(right.origin(), probeParent.childOrigin(1)), scope, InvalidType, right, methodCall.indexedChild(1), extraChildren).reconstituteOrigin();
                methodCall.setChild(1, right);
                extraChildren.clear();
                for (u32 i = 2; i < splitPoint.arity(); i ++)
                    extraChildren.push(splitPoint.indexedChild(i));
                ast = module->add(ASTKind::Stars, span(lhs.origin(), probeParent.childOrigin(1)), scope, InvalidType, lhs, methodCall, extraChildren);
            }
        }

        if (!lhs)
            lhs = resolveChild(module, ctx, NoRefTraits, ast, 0, ExpectValue).reconstituteOrigin(ast.childOrigin(0));
        if (!isTypeExpression(lhs, MayInstantiate) && (lhs.kind() != ASTKind::GetField || !isTypeExpression(lhs.child(1), ForbidInstantiation))) {
            // Not a type, so we just have to handle multiple stars. If there
            // multiple star operators (* or **) in the source, and both
            // operands are values not types, then:
            //  - The first star operator is the binary one.
            //  - All other star operators become dereference operators.
            // So x ** ** * y is (x ** (* (* (* y)))).
            computeScopes(module, scope, ast.child(1));
            AST rhs = resolveChild(module, ctx, NoRefTraits, ast, 1, ExpectValue);
            ASTKind binOp = ast.child(2).uintConst() == 2 ? ASTKind::Exp : ASTKind::Mul;
            for (u32 i = 3; i < ast.arity(); i ++) {
                for (u32 j = 0; j < ast.child(i).uintConst(); j ++)
                    rhs = module->add(ASTKind::Deref, origin(ast.childOrigin(0).first, ast.childOrigin(i).second), ast.scope(), InvalidType, rhs);
            }
            ast.setChild(1, rhs);
            ast.trimChildrenTo(2);
            ast.setKind(binOp);

            if (binOp == ASTKind::Exp) {
                // We need to fix the associativity - to simplify stars
                // resolution we parse exponentiation as left-associative, but
                // it should really be right-associative from this point on.
                ast = reassociate(module, ast, ASTKind::Exp);
            }
            return ast;
        }

        // Now things get complicated.

        // First we preprocess our arguments. On the left, we default to the
        // lhs of the stars. But because of general dirty evil hacks, we may
        // need to extract the type from the right-hand side of a GetField,
        // so that we correctly identify a case like ptr.i32*(i32) as a
        // constructor called method-style.
        IndexedAST base = lhs;
        ChangePosition changePos = { ast, 0 };
        bool lhsIsField = lhs.kind() == ASTKind::GetField;
        if (lhsIsField)
            base = lhs.indexedChild(1), changePos = { lhs, 1 };
        Type baseType = evaluateType(module, ctx, scope, base, changePos, MayInstantiate); // Should already be resolved.
        base = changePos.indexedCurrent();

        // We know we're going to be making a pointer, so we need to compute
        // the pointer type. If the lhs is a type, then the only valid parse
        // is for every star to be a pointer type operator. So we add layers
        // of pointers equal to the number of star operators.
        IndexedAST ptrNode = base;
        Type ptrType = baseType;
        for (u32 i = 2; i < ast.arity(); i ++) {
            for (u32 j = 0; j < ast.child(i).uintConst(); j ++) {
                ptrType = module->ptrType((i == ast.arity() - 1 && j == ast.child(i).uintConst() - 1 ? refTraits : NoRefTraits), ptrType);
                ptrNode = module->add(ASTKind::PtrType, span(ptrNode.origin(), ast.indexedChild(i).origin()), ast.scope(), ptrType, ptrNode).reconstituteOrigin();
            }
        }

        // TODO: We're not including pointer modifiers in the origin of the
        // resulting node. We probably should, to make error messages a little
        // clearer. But we'd have to thread the origin of these attributes all
        // the way through, which is a bit of a pain.
        if (refTraits & Own)
            ptrNode = module->add(ASTKind::OwnType, ptrNode.origin(), ast.scope(), ptrType, ptrNode).reconstituteOrigin();
        if (refTraits & Uninit)
            ptrNode = module->add(ASTKind::UninitType, ptrNode.origin(), ast.scope(), ptrType, ptrNode).reconstituteOrigin();

        // On the right, if our rhs is a call, we separate out the function.
        // This is needed to handle cases like i32*[4](x) - [4](x) parses as
        // calling a list on x, which is nonsensical, but makes sense in the
        // context of i32*.
        IndexedAST right = ast.indexedChild(1);
        bool rhsIsCall = right.kind() == ASTKind::Call || right.kind() == ASTKind::CallMethod;
        vec<AST> calls;
        while (right.kind() == ASTKind::Call || right.kind() == ASTKind::CallMethod) {
            calls.push(right);
            right = right.indexedChild(0);
        }

        IndexedAST resultNode;
        Type resultType;

        switch (right.kind()) {
            case ASTKind::List:
                // Can be a slice, a la i32*[], or an array, a la i32*[4].
                computeScopes(module, ast.scope(), ast.child(1)); // We have to do this because we couldn't safely compute scopes here in the last pass.
                if (right.arity() == 0) {
                    resultType = module->sliceType(ptrType);
                    resultNode = module->add(ASTKind::SliceType, span(ptrNode.origin(), right.origin()), ast.scope(), resultType, ptrNode).reconstituteOrigin();
                } else if (right.arity() == 1) {
                    if (right.child(0).kind() == ASTKind::Unsigned) {
                        if (!checkArrayDimension({ right, 0 }))
                            return module->add(ASTKind::Error);
                        auto size = right.child(0).uintConst();
                        resultType = module->arrayType(ptrType, (u32)size);
                    } else {
                        resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                        resultType = module->varType();
                    }
                    resultNode = module->add(ASTKind::ArrayType, span(ptrNode.origin(), right.origin()), ast.scope(), resultType, ptrNode, right.indexedChild(0)).reconstituteOrigin();
                    if (resultType.isVar())
                        (scope->function ? scope->function->typesThatNeedConst : module->typesThatNeedConst).push(resultNode.node);
                } else {
                    error(module, { right, 1 }, "Too many dimensions in array type expression.");
                    return module->add(ASTKind::Error);
                }
                break;
            case ASTKind::Paren:
            case ASTKind::Tuple: {
                // Either a function type, a la i32*(i32) or i32*(i32, i32); or
                // a constructor call, like i32*(0)
                computeScopes(module, ast.scope(), ast.child(1)); // Like the previous case, we have to ensure the scopes are computed.
                vec<IndexedAST> children;
                vec<Type> childTypes;
                if (right.kind() == ASTKind::Paren) {
                    children.push(resolveChild(module, ctx, NoRefTraits, right, 0, ExpectValue).reconstituteOrigin(right.childOrigin(0)));
                    if (isTypeExpression(right.child(0), ForbidInstantiation))
                        childTypes.push(evaluateType(module, ctx, ast.scope(), right.child(0), {}, ForbidInstantiation));
                } else for (u32 i = 0; i < right.arity(); i ++) {
                    children.push(resolveChild(module, ctx, NoRefTraits, right, i, ExpectValue).reconstituteOrigin(right.childOrigin(i)));
                    if (isTypeExpression(right.child(i), ForbidInstantiation))
                        childTypes.push(evaluateType(module, ctx, ast.scope(), right.child(i), {}, ForbidInstantiation));
                }
                if (childTypes.size() == children.size() && children.size() > 0) {
                    // If all children are types, assume it's a function type.
                    resultType = module->funType(ptrType, childTypes);
                    resultNode = module->add(ASTKind::FunType, span(ptrNode.origin(), right.origin()), ast.scope(), resultType, ptrNode, children).reconstituteOrigin();
                } else {
                    if (childTypes.size() > 0) {
                        u32 type = 0xffffffffu;
                        for (u32 i = 0; i < children.size(); i ++) if (isTypeExpression(children[i], ForbidInstantiation)) {
                            type = i;
                            break;
                        }
                        assert(type != 0xffffffffu);
                        error(module, { right, type }, "Unexpected type expression '", snippet(children[type]), "' in constructor.");
                        return module->add(ASTKind::Error);
                    }
                    vec<IndexedAST, 1> maybeFirst;
                    if (lhsIsField) // Method-style constructor call. If we do x.i32*(y), x is an argument.
                        maybeFirst.push(lhs.indexedChild(0));
                    resultType = ptrType;
                    resultNode = module->add(ASTKind::Construct, span(ptrNode.origin(), right.origin()), ast.scope(), resultType, ptrNode, maybeFirst, children).reconstituteOrigin();
                    return resultNode;
                }
                break;
            }
            case ASTKind::Splat:
            case ASTKind::Ident:
            case ASTKind::Literal:
                // A decl. It's a variable decl if the rhs was just an ident, a
                // la i32* x. It's a function decl if the rhs was a call.
                if (rhsIsCall) {
                    if (right.kind() == ASTKind::Splat)
                        error(module, right, "Expected identifier in function declaration.");
                    AST call = methodCall ? methodCall : calls.back();
                    vec<IndexedAST> arguments;
                    for (u32 i = 1; i < call.arity(); i ++) {
                        IndexedAST child = call.indexedChild(i);
                        if (i == 1 && methodCall) {
                            // This parameter.
                            arguments.push(module->add(ASTKind::VarDecl, child.origin(), InvalidScope, InvalidType, child, module->add(ASTKind::Ident, Identifier(KeywordThis)), module->add(ASTKind::Missing)).reconstituteOrigin());
                        } else if (child.kind() == ASTKind::NamedParameter) {
                            // Untyped argument with a default value.
                            arguments.push(module->add(ASTKind::VarDecl, child.origin(), InvalidScope, InvalidType, Missing, child.indexedChild(0), child.indexedChild(1)).reconstituteOrigin());
                        } else if (isParameterName(child)) {
                            // Untyped possibly-variadic argument with no default value.
                            arguments.push(module->add(ASTKind::VarDecl, call.origin(), InvalidScope, InvalidType, Missing, child, Missing).reconstituteOrigin());
                        } else
                            arguments.push(child);
                    }
                    IndexedAST argsTuple = module->add(ASTKind::Tuple, call.origin(), InvalidScope, InvalidType, arguments).reconstituteOrigin();
                    // If there was a raises clause or a body, we'd already
                    // know it was a fundecl at parse-time.
                    AST decl = module->add(ASTKind::FunDecl, ast.origin(), InvalidScope, InvalidType, ptrNode, right, argsTuple, Missing, Missing);
                    computeScopes(module, scope, decl);
                    return resolve(module, ctx, NoRefTraits, scope, none<AST>(), decl, ExpectValue);
                } else {
                    AST decl = module->add(ASTKind::VarDecl, ast.origin(), InvalidScope, InvalidType, ptrNode, right, Missing);
                    computeScopes(module, scope, decl);
                    return resolve(module, ctx, NoRefTraits, scope, none<AST>(), decl, ExpectValue);
                }
                break;
            default:
                unreachable("Invalid declarator '", right, "' in declaration.");
        }

        if (lhsIsField) {
            assert(isTypeExpression(resultNode, ForbidInstantiation)); // Should have returned early if this is a definition.
            lhs.setChild(1, resultNode);
            resultNode = lhs;
        }
        for (i64 i = i64(calls.size()) - 1; i >= 0; i --) {
            // Go back through any nested calls and resolve them. This handles
            // cases like i32*(i32)(x), where we need to first identify the
            // function type and then in the same expression identify the
            // constructor.
            calls[i].setChild(0, resultNode);
            resultNode = resolve(module, ctx, NoRefTraits, scope, none<AST>(), calls[i], ExpectValue).reconstituteOrigin();
        }

        if (methodCall) {
            methodCall.setChild(0, resultNode);
            resultNode = resolve(module, ctx, NoRefTraits, scope, none<AST>(), methodCall, ExpectValue).reconstituteOrigin();
        }

        return resultNode;
    }

    AST resolvePatternBinding(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, Symbol name, IndexPair<u32, u32> origin) {
        assert(!scope->findLocal(name));
        AST decl = module->add(ASTKind::VarDecl, origin, scope->index, InvalidType, Missing, module->add(ASTKind::Ident, Identifier(name)).withOrigin(origin), Missing);
        scope->add(VariableKind::Variable, decl, name);
        return resolve(module, ctx, refTraits, scope, none<AST>(), decl, ExpectValue);
    }

    void resolvePattern(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, ChangePosition patternPos, bool allowSplat) {
        AST pattern = patternPos.current();
        switch (pattern.kind()) {
            case ASTKind::Int:
            case ASTKind::Unsigned:
            case ASTKind::Float:
            case ASTKind::Bool:
            case ASTKind::Char:
                break;

            case ASTKind::Splat:
                assert(allowSplat);
                if (!pattern.child(0).missing()) {
                    assert(pattern.child(0).kind() == ASTKind::Local
                        || pattern.child(0).kind() == ASTKind::Global
                        || isIdentifier(pattern.child(0)));
                    resolvePattern(module, ctx, NoRefTraits, scope, { pattern, 0 }, false);
                }
                break;

            case ASTKind::Capture: {
                AST decl = module->add(ASTKind::VarDecl, patternPos.origin(), scope->index, InvalidType, Missing, pattern.withOrigin(patternPos.origin()), Missing);
                patternPos.replaceWith(resolve(module, ctx, refTraits, scope, none<AST>(), decl, ExpectValue));
                break;
            }
            case ASTKind::Local:
                patternPos.replaceWith(resolvePatternBinding(module, ctx, refTraits, scope, pattern.varInfo(scope->function).name, patternPos.origin()));
                break;
            case ASTKind::Global:
                patternPos.replaceWith(resolvePatternBinding(module, ctx, refTraits, scope, pattern.varInfo().name, patternPos.origin()));
                break;
            case ASTKind::Ident:
            case ASTKind::Literal:
                patternPos.replaceWith(resolvePatternBinding(module, ctx, refTraits, scope, pattern.symbol(), patternPos.origin()));
                break;

            case ASTKind::ResolvedFunction:
                // Must be a function name in an outer scope.
                patternPos.replaceWith(resolvePatternBinding(module, ctx, refTraits, scope, pattern.resolvedFunction()->name, patternPos.origin()));
                break;

            case ASTKind::VarDecl:
                assert(pattern.child(2).missing()); // Can't initialize within a pattern.
                break;

            case ASTKind::Construct:
                for (u32 i = 1; i < pattern.arity(); i ++)
                    resolvePattern(module, ctx, refTraits, scope, { pattern, i }, true);
                break;

            case ASTKind::List:
                for (u32 i = 0; i < pattern.arity(); i ++)
                    resolvePattern(module, ctx, refTraits, scope, { pattern, i }, true);
                break;

            case ASTKind::Tuple:
                for (u32 i = 0; i < pattern.arity(); i ++)
                    resolvePattern(module, ctx, refTraits, scope, { pattern, i }, true);
                break;

            case ASTKind::ResolvedGenericType:
            case ASTKind::Projection: {
                if (pattern.kind() == ASTKind::ResolvedGenericType) {
                    GenericType* type = getGenericType(pattern);
                    if (type->placeholder != InvalidType)
                        unreachable("We probably shouldn't be able to see recursive references and matching at the same time.");
                }
                Type result = instantiate(ctx, patternPos);
                patternPos.replaceWith(module->add(ASTKind::GenericInst, patternPos.origin(), patternPos.ast.scope(), result, pattern.withOrigin(patternPos.origin())));
                break;
            }

            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::TypeField:
            case ASTKind::PtrType:
            case ASTKind::SliceType:
            case ASTKind::ArrayType:
            case ASTKind::TupleType:
            case ASTKind::FunType:
            case ASTKind::OwnType:
            case ASTKind::UninitType:
            case ASTKind::GenericInst:
                break; // Bare type expressions can be used to check if a value matches a specific type.

            default:
                unreachable("Found illegal node in pattern ", pattern, ".");
        }
    }

    AST resolveFieldnameChild(Module* module, ResolutionContext& ctx, AST ast, u32 i, Expectation expectation) {
        auto scope = ast.scope();
        AST child = ast.child(i);
        if (!isIdentifier(child))
            return child;
        auto entry = module->naturalize(module->lookup(scope, child.symbol()));
        if (!entry)
            return child; // It's fine. It just means this child wasn't resolvable to a type.
        if (entry.kind() != VariableKind::Type && entry.kind() != VariableKind::TypeParameter)
            return child;
        if (entry.hasDecl()) {
            auto result = resolveTypeForDecl(module, ctx, NoRefTraits, entry.decl(), nullptr);
            type_assert(result.isType());
            entry.setType(result.typeIndex);
        }
        if (entry.isGlobal())
            ast.setChild(i, module->add(ASTKind::GlobalTypename, Global(entry.index())));
        else
            ast.setChild(i, module->add(ASTKind::Typename, Local(entry.index())));
        return ast.child(i);
    }

    AST resolveNew(Module* module, ResolutionContext& ctx, RefTraits refTraits, AST ast) {
        if (ast.child(0).kind() == ASTKind::GetIndex) {
            AST base = resolveChild(module, ctx, NoRefTraits, ast.child(0), 0, ExpectType);
            if (isTypeExpression(base, MayInstantiate)) {
                // new T[n]
                ast.setKind(ASTKind::NewArray);
                ast.setType(module->sliceType(Own | Uninit, evaluateType(module, ctx, ast.scope(), base, { ast.child(0), 0 }, MayInstantiate)));
                ast.setChild(0, resolveChild(module, ctx, refTraits, ast.child(0), 1, ExpectValue));
                return ast;
            }
        }
        AST child = resolveChild(module, ctx, NoRefTraits, ast, 0, ExpectValue);
        if (isTypeExpression(child, MayInstantiate)) {
            // new T
            Type resolvedType = evaluateType(module, ctx, ast.scope(), child, { ast, 0 }, MayInstantiate);
            ast.setChild(0, module->add(ASTKind::Missing));
            ast.setType(module->ptrType(Own | Uninit, resolvedType));
            return ast;
        }

        if (child.kind() == ASTKind::Construct) {
            // new T(...)
            ast.setType(module->ptrType(Own, child.type()));
        }

        // new <expr>
        return ast;
    }

    bool validateCondition(AST ast, bool allowIs) {
        switch (ast.kind()) {
            case ASTKind::Is:
                return allowIs;
            case ASTKind::Paren:
                return validateCondition(ast.child(0), allowIs);
            case ASTKind::And:
                return validateCondition(ast.child(0), allowIs) && validateCondition(ast.child(1), allowIs);
            default:
                for (AST child : ast) {
                    if (!validateCondition(child, false))
                        return false;
                }
                return true;
        }
    }

    AST resolve(Module* module, ResolutionContext& ctx, RefTraits refTraits, Scope* scope, maybe<AST> parent, AST ast, Expectation expectation) {
        switch (ast.kind()) {
            case ASTKind::Local:
            case ASTKind::Global:
            case ASTKind::Const:
            case ASTKind::GlobalConst:
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
                // Already resolved, somehow.
                return ast;
            case ASTKind::Missing:
            case ASTKind::Error:
                return ast;
            case ASTKind::Ident: {
                auto entry = module->naturalize(module->lookup(scope, ast.symbol()));
                return resolveIdentifier(module, ctx, scope, *parent, ast, entry, expectation);
            }
            case ASTKind::GetIndex: {
                AST lhs = resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (isTypeExpression(lhs, MayInstantiate)) {
                    Type resultType;
                    if (ast.child(1).kind() == ASTKind::Unsigned) {
                        if (!checkArrayDimension({ ast, 1 }))
                            return module->add(ASTKind::Error);
                        auto size = ast.child(1).uintConst();
                        resultType = module->arrayType(evaluateType(module, ctx, scope, lhs, { ast, 0 }, MayInstantiate), u32(size));
                    } else {
                        resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                        resultType = module->varType();
                    }
                    ast.setType(resultType);
                    ast.setKind(ASTKind::ArrayType);
                    if (resultType.isVar())
                        (scope->function ? scope->function->typesThatNeedConst : module->typesThatNeedConst).push(ast.node);
                } else if (lhs.kind() == ASTKind::GetField && isTypeExpression(lhs.child(1), ForbidInstantiation)) {
                    Type fieldType = evaluateType(module, ctx, scope, lhs.child(1), {}, ForbidInstantiation);
                    Type resultType;
                    if (ast.child(1).kind() == ASTKind::Unsigned) {
                        if (!checkArrayDimension({ ast, 1 }))
                            return module->add(ASTKind::Error);
                        auto size = ast.child(1).uintConst();
                        resultType = module->arrayType(fieldType, u32(size));
                    } else {
                        resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                        resultType = module->varType();
                    }
                    auto size = ast.child(1).uintConst();
                    lhs.setChild(1, module->add(ASTKind::ArrayType, ast.origin(), ast.scope(), resultType, lhs.indexedChild(1), ast.indexedChild(1)));
                    if (resultType.isVar())
                        (scope->function ? scope->function->typesThatNeedConst : module->typesThatNeedConst).push(lhs.child(1).node);
                    return lhs;
                } else {
                    resolveChild(module, ctx, NoRefTraits, ast, 1, ExpectValue);
                }
                return ast;
            }
            case ASTKind::GetSlice: {
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (!ast.child(1).missing())
                    resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                if (!ast.child(2).missing())
                    resolveChild(module, ctx, refTraits, ast, 2, ExpectValue);
                return ast;
            }
            case ASTKind::GetIndices: {
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                for (u32 i = 1; i < ast.arity(); i ++)
                    resolveChild(module, ctx, NoRefTraits, ast, i, ExpectValue);
                return ast;
            }
            case ASTKind::SliceType: {
                if (ast.typeIndex() != InvalidType)
                    return ast;
                AST lhs = resolveChild(module, ctx, NoRefTraits, ast, 0, ExpectType);
                if (isTypeExpression(lhs, MayInstantiate)) {
                    ast.setType(module->sliceType(refTraits, evaluateType(module, ctx, scope, lhs, { ast, 0 }, MayInstantiate)));
                    if (refTraits & Own)
                        ast = module->add(ASTKind::OwnType, ast.origin(), ast.scope(), ast.type(), ast.reconstituteOrigin());
                    if (refTraits & Uninit)
                        ast = module->add(ASTKind::UninitType, ast.origin(), ast.scope(), ast.type(), ast.reconstituteOrigin());
                    return ast;
                } else if (lhs.kind() == ASTKind::GetField && isTypeExpression(lhs.child(1), ForbidInstantiation)) {
                    Type fieldType = evaluateType(module, ctx, scope, lhs.child(1), {}, ForbidInstantiation);
                    lhs.setChild(1, module->add(ASTKind::SliceType, ast.origin(), ast.scope(), module->sliceType(fieldType), lhs.indexedChild(1)));
                    return lhs;
                }
                error(module, { ast, 0 }, "Expected type in slice type expression, found '", snippet(ast, 0), "'.");
                return module->add(ASTKind::Error);
            }
            case ASTKind::PtrType: {
                if (ast.typeIndex() != InvalidType)
                    return ast;
                resolveChild(module, ctx, NoRefTraits, ast, 0, ExpectType);
                if (!isTypeExpression(ast.child(0), MayInstantiate)) {
                    error(module, { ast, 0 }, "Expected type in pointer type expression, found '", snippet(ast, 0), "'.");
                    return module->add(ASTKind::Error);
                }
                ast.setType(module->ptrType(refTraits, evaluateType(module, ctx, scope, ast.child(0), { ast, 0 }, MayInstantiate)));
                if (refTraits & Own)
                    ast = module->add(ASTKind::OwnType, ast.origin(), ast.scope(), ast.type(), ast.reconstituteOrigin());
                if (refTraits & Uninit)
                    ast = module->add(ASTKind::UninitType, ast.origin(), ast.scope(), ast.type(), ast.reconstituteOrigin());
                return ast;
            }
            case ASTKind::OwnType:
            case ASTKind::UninitType: {
                if (ast.typeIndex() != InvalidType)
                    return ast;
                RefTraits traits = ast.kind() == ASTKind::OwnType ? Own : Uninit;
                return resolveChild(module, ctx, refTraits | traits, ast, 0, ExpectType);
            }
            case ASTKind::ArrayType: {
                AST base = resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (!isTypeExpression(base, MayInstantiate)) {
                    error(module, { ast, 0 }, "Expected type in array type expression, found '", snippet(ast, 0), "'.");
                    return module->add(ASTKind::Error);
                }
                Type resultType;
                if (ast.child(1).kind() == ASTKind::Unsigned) {
                    if (!checkArrayDimension({ ast, 1 }))
                        return module->add(ASTKind::Error);
                    auto size = ast.child(1).uintConst();
                    resultType = module->arrayType(evaluateType(module, ctx, scope, base, { ast, 0 }, MayInstantiate), u32(size));
                } else {
                    resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                    resultType = module->varType();
                }
                ast.setKind(ASTKind::ArrayType);
                ast.setType(resultType);
                if (resultType.isVar())
                    (scope->function ? scope->function->typesThatNeedConst : module->typesThatNeedConst).push(ast.node);
                return ast;
            }
            case ASTKind::TupleType: {
                vec<Type> types;
                for (u32 i = 0; i < ast.arity(); i ++) {
                    resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                    if (!isTypeExpression(ast.child(i), ForbidInstantiation)) {
                        error(module, { ast, i }, "Expected type in tuple type expression, found '", snippet(ast, i), "'.");
                        continue;
                    }
                    types.push(evaluateType(module, ctx, scope, ast.child(i), {}, ForbidInstantiation));
                }
                ast.setType(module->tupleType(types));
                return ast;
            }
            case ASTKind::FunType: {
                Type returnType = evaluateType(module, ctx, scope, ast.child(0), {}, ForbidInstantiation);
                vec<Type> params;
                for (u32 i = 1; i < ast.arity(); i ++) {
                    resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                    if (!isTypeExpression(ast.child(i), ForbidInstantiation)) {
                        error(module, { ast, i }, "Expected type in function type expression, found '", snippet(ast, i), "'.");
                        continue;
                    }
                    params.push(evaluateType(module, ctx, scope, ast.child(i), {}, ForbidInstantiation));
                }
                ast.setType(module->funType(returnType, params));
                return ast;
            }
            case ASTKind::GenericInst: {
                resolveChild(module, ctx, NoRefTraits, ast, 0, ExpectType);
                assert(isGenericTypeExpression(ast.child(0)));

                vec<TypeIndex> types;
                bool didError = false;
                for (u32 i = 1; i < ast.arity(); i ++) {
                    resolveChild(module, ctx, NoRefTraits, ast, i, ExpectValue);
                    if (!isTypeExpression(ast.child(i), ForbidInstantiation)) {
                        error(module, { ast, i }, "Expected type parameter in instantiation of generic type '", snippet(ast, 0), "', found '", snippet(ast, i), "'.");
                        didError = true;
                        continue;
                    }
                    Type type = evaluateType(module, ctx, scope, ast.child(i), {}, ForbidInstantiation);
                    types.push(type.index);
                }
                if (didError)
                    return module->add(ASTKind::Error);
                ast.setType(instantiate(ast.child(0).genericType(), types, ctx.isInTypeDecl() ? ctx.typeDecls.back().instantiatedTypes : nullptr, ctx));
                return ast;
            }
            case ASTKind::Projection:
                return ast;
            case ASTKind::New:
                return resolveNew(module, ctx, refTraits, ast);
            case ASTKind::GetField: {
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (ast.child(0).kind() == ASTKind::ResolvedNamespace) {
                    assert(isIdentifier(ast.child(1)));
                    auto result = ast.child(0).resolvedNamespace()->lookup(ast.child(1).symbol());
                    if (!result) {
                        error(module, { ast, 1 }, "Couldn't resolve member '", snippet(ast, 1), "' within namespace '", snippet(ast, 0), "'.");
                        return module->add(ASTKind::Error);
                    }
                    AST resolved = resolveIdentifier(module, ctx, scope, ast, ast.child(1), module->naturalize({ result.scope, result.index }), ExpectValue);
                    return resolved;
                }

                if (isGenericTypeExpression(ast.child(0))) {
                    assert(isIdentifier(ast.child(1)));
                    ast.setKind(ASTKind::Projection);
                    return ast;
                }

                if (ast.child(1).kind() == ASTKind::OwnType || ast.child(1).kind() == ASTKind::UninitType) {
                    AST resolvedField = resolveChild(module, ctx, refTraits, ast, 1, ExpectType);
                    assert(resolvedField.kind() == ASTKind::Construct); // Must be the case, for this to be valid.
                    vec<IndexedAST> nestedChildren;
                    for (u32 i = 1; i < resolvedField.arity(); i ++)
                        nestedChildren.push(resolvedField.indexedChild(i));
                    return module->add(ASTKind::Construct, resolvedField.origin(), resolvedField.scope(), resolvedField.type(), ast.indexedChild(0), nestedChildren);
                }

                if (isTypeExpression(ast.child(0), MayInstantiate)) {
                    if (auto typeField = resolveTypeField(module, ctx, scope, ast.indexedChild(0), ast.indexedChild(1)))
                        return *typeField;
                    // Otherwise, assume the base is meant to be interpreted
                    // as a value, i.e. it's an atom type. This is a little
                    // weird, but we might as well leave the error reporting to
                    // the typechecker.
                }
                resolveFieldnameChild(module, ctx, ast, 1, ExpectValue);
                return ast;
            }
            case ASTKind::AddrField:
            case ASTKind::EnsureAddrField: {
                // These must have arisen from a previous resolution - we can
                // assume they are well-formed.
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                // We don't resolve the other child.
                return ast;
            }
            case ASTKind::SetField: {
                // Likewise, must have originated from a previous resolution,
                // we assume it's well-formed and don't resolve the first child
                // since it's a field not a defined identifier.
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                resolveChild(module, ctx, refTraits, ast, 2, ExpectValue);
                return ast;
            }
            case ASTKind::GetFields: {
                vec<Type> types;
                vec<IndexedAST> children;
                bool foundAnyNonType = false;
                for (u32 i = 1; i < ast.arity(); i ++) {
                    AST child = resolveFieldnameChild(module, ctx, ast, i, ExpectValue);
                    if (!isTypeExpression(child, ForbidInstantiation)) {
                        foundAnyNonType = true;
                        children.push(child.reconstituteOrigin(ast.childOrigin(i)));
                        continue;
                    }
                    children.push(child.reconstituteOrigin(ast.childOrigin(i)));
                    types.push(evaluateType(module, ctx, scope, child, {}, ForbidInstantiation));
                }
                if (foundAnyNonType) {
                    if (types.size() > 0) {
                        for (u32 i = 0; i < children.size(); i ++) if (isTypeExpression(children[i], ForbidInstantiation)) {
                            error(module, children[i], "Unexpected type expression '", snippet(children[i]), "' in multi-field access.");
                            return module->add(ASTKind::Error);
                        }
                        unreachable("Should've found a non-type child and returned.");
                    }
                    resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                    return ast;
                }
                ast.setKind(ASTKind::GetField);
                ast.trimChildrenTo(2);
                ast.setChild(1, module->add(ASTKind::TupleType, ast.origin(), ast.scope(), module->tupleType(types), children));
                return ast;
            }
            case ASTKind::Stars:
                return resolveStars(module, ctx, refTraits, scope, ast, expectation);
            case ASTKind::Case: {
                // We don't need a rule for match itself.
                AST pattern = resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (!pattern.missing())
                    resolvePattern(module, ctx, refTraits, ast.scope(), { ast, 0 }, false);

                // Our scope should be fully populated now. So we can resolve the body.
                resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                return ast;
            }
            case ASTKind::Is: {
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                AST pattern = resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                if (!pattern.missing())
                    resolvePattern(module, ctx, refTraits, ast.scope(), { ast, 1 }, false);
                return ast;
            }
            case ASTKind::AliasDecl:
            case ASTKind::NamedDecl:
            case ASTKind::StructDecl:
            case ASTKind::UnionDecl:
            case ASTKind::NamedCaseDecl:
            case ASTKind::StructCaseDecl:
            case ASTKind::UnionCaseDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericNamedDecl:
            case ASTKind::GenericUnionDecl: {
                resolveTypeForDecl(module, ctx, NoRefTraits, ast, nullptr);
                return ast;
            }
            case ASTKind::GenericAliasDecl:
                unreachable("TODO: Implement generic alias decls.");
            case ASTKind::UseModule:
            case ASTKind::UseLocal:
                return module->add(ASTKind::Do, ast.origin(), ast.scope(), InvalidType);
            case ASTKind::VarDecl: {
                if (ast.child(0).missing()) {
                    ast.setType(module->varType());
                    if (ctx.isInTypeDecl())
                        ast.setChild(0, module->add(ASTKind::Ident, Identifier(ctx.reportTypeParameter(ast.type(), ast.childOrigin(0)))));
                } else {
                    AST type = resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                    if (type.missing() || type.kind() == ASTKind::Error)
                        return type;
                    if (!isTypeExpression(type, MayInstantiate)) {
                        error(module, { ast, 0 }, "Expected type expression in variable declaration, found '", snippet(ast, 0), "'.");
                        return module->add(ASTKind::Error);
                    }
                    ast.setType(evaluateType(module, ctx, scope, ast.child(0), { ast, 0 }, MayInstantiate));
                    if (isGenericTypeExpression(ast.child(0)))
                        ctx.reportGenericField({ ast, 0 }, ast.type());
                }
                if (isParameterName(ast.child(1))) {
                    auto entry = module->lookup(scope, parameterName(ast.child(1)));
                    assert(entry);
                    entry.setType(ast.type());
                    resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                } else if (ast.child(1).kind() == ASTKind::Capture) {
                    assert(scope->function->isCoroutine);
                    auto& capture = scope->function->captures[ast.child(1).variable()];
                    capture.type = ast.typeIndex();
                    scope->function->locals[capture.index].type = ast.typeIndex();
                } else if (ast.child(1).kind() == ASTKind::Local || ast.child(1).kind() == ASTKind::Global) {
                    auto& info = scope->function ? scope->function->locals[ast.child(1).variable()] : scope->module->globals[ast.child(1).variable()];
                    info.type = ast.type().index;
                } else if (!ast.child(1).missing()) {
                    // Must be some kind of pattern.
                    if (ast.child(2).missing()) {
                        error(module, ast, "Compound variable declaration must have an initializer.");
                        return module->add(ASTKind::Error);
                    }
                    if (ast.child(2).kind() == ASTKind::Uninit) {
                        error(module, { ast, 2 }, "Initializer for compound variable declaration can't be 'uninit'.");
                        return module->add(ASTKind::Error);
                    }
                    AST pattern = resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                    resolvePattern(module, ctx, refTraits, scope, { ast, 1 }, false);
                }
                if (ast.child(2).kind() != ASTKind::Uninit)
                    resolveChild(module, ctx, refTraits, ast, 2, ExpectValue);
                return ast;
            }
            case ASTKind::FunDecl: {
                vec<Type> argumentTypes;
                Function* function = ast.function();

                if (ast.child(0).missing())
                    function->isGeneric = true;

                vec<triple<Symbol, TypeIndex, IndexPair<u32, u32>>> discoveredTypeParameters;
                ctx.typeDecls.push({ ast.scope(), &discoveredTypeParameters, nullptr, true });

                // First we have to see if the function is generic.
                for (auto [i, a] : enumerate(ast.child(2))) switch (a.kind()) {
                    case ASTKind::AliasDecl: {
                        AST arg = a;
                        function->isGeneric = true;
                        arg.setType(module->varType());
                        auto entry = ast.scope()->findLocal(a.child(0).symbol());
                        assert(entry);
                        function->typeParameterDecls.push(arg.node);
                        function->locals[entry.index].type = arg.typeIndex();
                        break;
                    }
                    case ASTKind::VarDecl: {
                        AST arg = a;
                        if (arg.child(1).kind() == ASTKind::Splat) {
                            // Variadic!
                            function->isVariadic = true;
                            function->isGeneric = true; // All variadic functions are templates.
                            if (i != ast.child(2).arity() - 1)
                                error(module, arg.indexedChild(1), "Variadic parameter must be the last parameter of a function.");
                            arg.setChild(1, arg.child(1).child(0));
                        }
                        if (arg.child(0).missing() && arg.child(2).missing()) {
                            auto entry = module->naturalize(module->lookup(ast.scope(), parameterName(arg.child(1))));
                            if (entry && (entry.kind() == VariableKind::Type || entry.kind() == VariableKind::TypeParameter)) {
                                arg.setChild(0, resolve(module, ctx, refTraits, ast.scope(), some<AST>(arg), arg.child(1), ExpectValue));
                                arg.setChild(1, module->add(ASTKind::Missing));
                                break;
                            }
                            // Must be a generic parameter declaration.
                            function->isGeneric = true;
                            computeScopes(module, ast.scope(), arg);
                            resolve(module, ctx, refTraits, ast.scope(), some<AST>(arg), arg.child(1), ExpectValue);
                            break;
                        } else
                            resolveChild(module, ctx, NoRefTraits, arg, 0, ExpectType);
                        break;
                    }
                    default:
                        break;
                }

                Type returnType;
                if (ast.child(0).missing())
                    returnType = module->varType();
                else {
                    AST ret = resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                    if (!isTypeExpression(ret, MayInstantiate)) {
                        error(module, { ast, 0 }, "Expected return type, found non-type expression.");
                        return module->add(ASTKind::Error);
                    }
                    returnType = evaluateType(module, ctx, ast.scope(), ret, { ast, 0 }, MayInstantiate);
                }

                // Get the receiver type if we're a method, before we clobber
                // the function's name.
                if (ast.child(1).kind() == ASTKind::GetField) {
                    setScopes(module, scope, ast.child(1));
                    auto receiver = ast.child(1).indexedChild(0);
                    AST thisParam = module->add(ASTKind::VarDecl, receiver.origin(), ast.scope(), InvalidType, receiver, module->add(ASTKind::Ident, Identifier(KeywordThis)).withOrigin(receiver.origin()), module->add(ASTKind::Missing)).reconstituteOrigin();
                    computeScopes(module, ast.scope(), thisParam);
                    vec<IndexedAST> prevParams;
                    for (u32 i = 0; i < ast.child(2).arity(); i ++)
                        prevParams.push(ast.child(2).indexedChild(i));
                    ast.setChild(2, module->add(ASTKind::Tuple, ast.child(2).origin(), ast.scope(), InvalidType, thisParam.reconstituteOrigin(), prevParams));
                    resolveChild(module, ctx, refTraits, ast.child(2), 0, ExpectValue);
                    if (ast.child(2).child(0).kind() == ASTKind::Error)
                        return ast.child(2).child(0);

                    Type receiverType = expand(ast.child(2).child(0).type());
                    if (receiverType.isPtr())
                        receiverType = expand(receiverType.asPtr().elementType());
                    if (isNominal(receiverType.kind())) {
                        Scope* scope = getScope(receiverType);
                        for (const auto& e : scope->entries) {
                            const auto& info = scope->function ? scope->function->locals[e.value] : scope->module->globals[e.value];
                            if (!ast.scope()->findLocal(e.key)) { // Function parameters shadow type members.
                                if (info.kind == VariableKind::Member || info.kind == VariableKind::Variable)
                                    ast.scope()->add(VariableKind::ThisAccess, ast, e.key);
                                else if (info.kind == VariableKind::Constant)
                                    ast.scope()->addConstantIndirect(ast.module, ast, scope, info.constantIndex, e.key);
                                else
                                    ast.scope()->addIndirect(ast.module, ast, scope, e.value, e.key);
                            }
                        }
                    }
                }

                ctx.typeDecls.pop();

                if (discoveredTypeParameters.size()) {
                    function->isGeneric = true;

                    vec<IndexedAST> paramNodes;
                    for (const auto [s, t, o] : discoveredTypeParameters) {
                        AST param = module->add(ASTKind::AliasDecl, o, ast.scope(), t, module->add(ASTKind::Ident, Identifier(s)).withOrigin(o), Missing, Missing);
                        computeScopes(module, ast.scope(), param);
                        paramNodes.push(param.reconstituteOrigin());
                        function->typeParameterDecls.push(paramNodes.back().node);
                    }
                    for (u32 i = 0; i < ast.child(2).arity(); i ++)
                        paramNodes.push(ast.child(2).indexedChild(i));
                    ast.setChild(2, module->add(ASTKind::Tuple, ast.childOrigin(2), ast.scope(), InvalidType, paramNodes));
                }

                if (function->isGeneric) {
                    ast.setKind(ASTKind::GenericFunDecl);

                    // Since the name is now saved in the Function struct, we
                    // reuse this field of the FunDecl to store a linked list
                    // of all instantiations of this function. This roots them
                    // to the tree instead of needing to be stored separately.
                    ast.setChild(1, module->add(ASTKind::Missing));
                }

                for (auto [i, a] : enumerate(ast.child(2))) switch (a.kind()) {
                    case ASTKind::AliasDecl:
                        resolveChild(module, ctx, refTraits, a, 0, ExpectType);
                        break;
                    case ASTKind::ConstVarDecl:
                        unreachable("TODO: Implement constant, type, and generic parameters.");
                    default: {
                        bool alreadyResolved = false;
                        AST arg = a;
                        if (arg.kind() != ASTKind::VarDecl) {
                            IndexedAST resolvedArg = resolve(module, ctx, refTraits, ast.scope(), some<AST>(ast.child(2)), arg, ExpectType).reconstituteOrigin(ast.child(2).childOrigin(i));
                            if (resolvedArg.kind() == ASTKind::VarDecl || resolvedArg.kind() == ASTKind::Error)
                                arg = resolvedArg, alreadyResolved = true;
                            else if (isTypeExpression(resolvedArg, MayInstantiate)) {
                                // This is an assertion, because if we reach
                                // here with a non-type singleton, it should
                                // already have been turned into a vardecl.
                                arg = module->add(ASTKind::VarDecl, resolvedArg.origin(), resolvedArg.scope(), InvalidType, resolvedArg, Missing, Missing);
                            } else {
                                // Something went wrong downstream of us, all
                                // we can do is communicate that back up.
                                arg = module->add(ASTKind::Error), alreadyResolved = true;
                            }
                        }
                        AST resolvedArg = alreadyResolved ? arg : resolve(module, ctx, refTraits, ast.scope(), some<AST>(ast.child(2)), arg, ExpectValue);
                        ast.child(2).setChild(i, resolvedArg);
                        if (resolvedArg.kind() == ASTKind::Error || resolvedArg.child(1).kind() == ASTKind::Error)
                            break;
                        if (!resolvedArg.child(1).missing()) {
                            auto& entry = resolvedArg.child(1).varInfo(ast.function());
                            entry.type = resolvedArg.type().index;
                        }
                        argumentTypes.push(resolvedArg.type());
                        break;
                    }
                }

                VariableHandle entry;
                if (function->name != InvalidSymbol) {
                    entry = module->lookup(scope, function->name);
                    assert(entry);
                }

                if (!function->isGeneric) {
                    ast.setChild(1, module->add(ASTKind::ResolvedFunction, function));
                    resolveChild(module, ctx, refTraits, ast, 3, ExpectValue);

                    // We intentionally skipped resolving scopes earlier, since
                    // we didn't know if the function was generic or not.
                    computeScopes(module, ast.scope(), ast.child(4));
                    resolveChild(module, ctx, refTraits, ast, 4, ExpectValue);
                }

                FunctionBuilder builder(module->types, function, returnType, argumentTypes);
                if (function->isCoroutine)
                    builder.setCoroutine();
                Type funcType = module->funType(builder);
                if (function->isGeneric)
                    function->genericType = funcType.index;

                if (function->name != InvalidSymbol)
                    entry.setType(funcType);
                ast.setType(funcType);
                function->typeIndex = funcType.index;

                return ast;
            }
            case ASTKind::AddressOf: {
                ctx.reportAddressOf(ast.node);
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                return ast;
            }
            case ASTKind::Assign:
            case ASTKind::AddEq:
            case ASTKind::SubEq:
            case ASTKind::MulEq:
            case ASTKind::DivEq:
            case ASTKind::RemEq:
            case ASTKind::ExpEq:
            case ASTKind::BitAndEq:
            case ASTKind::BitOrEq:
            case ASTKind::BitXorEq:
            case ASTKind::BitShlEq:
            case ASTKind::BitShrEq:
            case ASTKind::BitRolEq:
            case ASTKind::BitRorEq:
                ctx.reportAssignment(ast.node);
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                return ast;
            case ASTKind::PreIncr:
            case ASTKind::PostIncr:
            case ASTKind::PreDecr:
            case ASTKind::PostDecr:
                ctx.reportAssignment(ast.node);
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                return ast;
            case ASTKind::Paren: {
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (isTypeExpression(ast.child(0), ForbidInstantiation)) {
                    ast.setKind(ASTKind::TupleType);
                    ast.setType(module->tupleType(evaluateType(module, ctx, scope, ast.child(0), {}, ForbidInstantiation)));
                }
                return ast;
            }
            case ASTKind::Length: {
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                if (isTypeExpression(ast.child(0), ForbidInstantiation))
                    ast.setKind(ASTKind::SizeOf);
                return ast;
            }
            case ASTKind::Splat: {
                assert(parent);
                ctx.reportSplat(*parent, ast);
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                return ast;
            }
            case ASTKind::Construct: {
                // Most instances of Construct arise from constructor calls
                // resolved during this pass; those shouldn't flow to here, but
                // if they do, they will already have their type set - and we
                // shouldn't re-resolve them.
                if (ast.type() != InvalidType)
                    return ast;

                // The remaining case we have a Construct node that flows into
                // type resolution already formed is through the `as` operator,
                // and that's basically what the following impl is meant to
                // apply to.
                resolveChild(module, ctx, refTraits, ast, 0, ExpectType);
                if (ast.child(0).kind() == ASTKind::Error)
                    return module->add(ASTKind::Error);

                if (!isTypeExpression(ast.child(0), MayInstantiate)) {
                    error(module, { ast, 0 }, "Expected type expression in constructor.");
                    return module->add(ASTKind::Error);
                }

                ast.setType(evaluateType(module, ctx, scope, ast.child(0), { ast, 0 }, MayInstantiate));
                for (u32 i = 1; i < ast.arity(); i ++)
                    resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                return ast;
            }
            case ASTKind::Tuple: {
                bool hasAnyType = false, hasAnyNonType = false;
                vec<Type> types;
                for (u32 i = 0; i < ast.arity(); i ++) {
                    resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                    if (isTypeExpression(ast.child(i), ForbidInstantiation)) {
                        hasAnyType = true;
                        types.push(evaluateType(module, ctx, scope, ast.child(i), {}, ForbidInstantiation));
                    } else
                        hasAnyNonType = true;
                }
                if (hasAnyType && !hasAnyNonType) {
                    ast.setKind(ASTKind::TupleType);
                    ast.setType(module->tupleType(types));
                }
                // Note that we allow a mix of type and non-type expressions,
                // specifically to support the case that some of those types
                // are really atom expressions i.e. (Nil, 42).
                return ast;
            }
            case ASTKind::CallMethod:
                return resolveCall(module, ctx, refTraits, scope, ast, ExpectValue);
            case ASTKind::Call:
                return resolveCall(module, ctx, refTraits, scope, ast, ExpectValue);
            case ASTKind::If:
            case ASTKind::While: {
                // We do some validation to make sure if these constructs
                // contain `is` expressions, that they only appear in
                // conjunctions.
                // type_assert(validateCondition(ast.child(0), true));
                for (u32 i : indices(ast))
                    resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                return ast;
            }
            case ASTKind::IteratorBinding:
                resolveChild(module, ctx, refTraits, ast, 1, ExpectValue);
                return ast;
            case ASTKind::RangeIncrBinding:
            case ASTKind::RangeDecrBinding:
                resolveChild(module, ctx, refTraits, ast, 0, ExpectValue);
                resolveChild(module, ctx, refTraits, ast, 2, ExpectValue);
                return ast;
            case ASTKind::For:
            case ASTKind::ForExpr:
            case ASTKind::SplatForExpr:
                // We use the parent scope, and only resolve the binding
                // groups, which in turn only resolve their input values.
                for (u32 i = 0; i < ast.arity() - 1; i ++)
                    ast.setChild(i, resolve(module, ctx, refTraits, scope, some<AST>(ast), ast.child(i), ExpectValue));
                return ast;
            case ASTKind::Break:
            case ASTKind::Continue:
                while (scope) {
                    if (scope->kind == ScopeKind::Block && isLoop(module->node(scope->owner)))
                            return ast;
                    if (scope->kind != ScopeKind::Block)
                        break;
                    scope = scope->parent;
                }
                error(module, ast, ast.kind() == ASTKind::Break ? "Break" : "Continue", " statement may not appear outside a loop.");
                return module->add(ASTKind::Error);
            case ASTKind::Multibreak: {
                IndexedAST outermost;
                for (u32 i = 0; i < ast.arity(); i ++) {
                    assert(ast.child(i).kind() == ASTKind::Break || i == ast.arity() - 1);
                    while (scope) {
                        if (scope->kind == ScopeKind::Block && isLoop(module->node(scope->owner))) {
                            outermost = module->node(scope->owner).reconstituteOrigin();
                            scope = scope->parent;
                            break;
                        }
                        if (scope->kind != ScopeKind::Block) {
                            auto& e = error(module, ast.indexedChild(i), "Not enough loops around nested break/continue statement.");
                            if (outermost)
                                e.note(module, outermost, "Outermost loop found here.");
                            return module->add(ASTKind::Error);
                        }
                        scope = scope->parent;
                    }
                    if (!scope) {
                        auto& e = error(module, ast.indexedChild(i), "Not enough loops around nested break/continue statement.");
                        if (outermost)
                            e.note(module, outermost, "Outermost loop found here.");
                        return module->add(ASTKind::Error);
                    }
                }
                return ast;
            }
            default:
                if (ast.isLeaf()) // Nothing to do by default, we handle the necessary leaves above.
                    return ast;
                for (u32 i : indices(ast))
                    resolveChild(module, ctx, refTraits, ast, i, ExpectValue);
                return ast;
        }
    }

    void resolveLateUses(Module* module, ResolutionContext& ctx) {
        for (const LateUse& use : ctx.lateUses) {
            Scope* scope = module->scopes[use.scope];
            AST ast = module->node(use.node);
            for (u32 i = 0; i < ast.arity(); i ++) if (isIdentifier(ast.child(i))) {
                auto entry = module->naturalize(module->lookup(scope, ast.symbol()));
                if (!entry) {
                    error(module, { ast, i }, "Undefined variable '", module->str(ast.child(i).symbol()), "'.");
                    continue;
                }
                switch (entry.kind()) {
                    case VariableKind::Variable:
                    case VariableKind::Function:
                        if (entry.isGlobal())
                            ast.setChild(i, module->add(ASTKind::Global, Global(entry.index())));
                        else
                            ast.setChild(i, module->add(ASTKind::Local, Local(entry.index())));
                    default:
                        unreachable("Late defs should be variables or functions.");
                }
            }
        }
    }

    void resolveAccessChains(Module* module, AST ast) {
        switch (ast.kind()) {
            case ASTKind::GetField:
            case ASTKind::GetFields:
            case ASTKind::GetSlice:
            case ASTKind::GetIndex:
            case ASTKind::GetIndices:
                ast.setChild(0, fixupAccessBase(module, ast.child(0)));
                break;
            default:
                break;
        }
        for (u32 i : indices(ast))
            resolveAccessChains(module, ast.child(i));
    }

    void resolveAssignments(Module* module, ResolutionContext& ctx) {
        for (NodeIndex n : ctx.assignments) {
            AST ast = module->node(n);
            IndexedAST base = ast.indexedChild(0);
            AST value;
            if (ast.arity() > 1)
                value = ast.child(1);
            if (ast.kind() == ASTKind::Assign) {
                switch (base.kind()) {
                    case ASTKind::GetIndex:
                        module->replace(ast, ASTKind::SetIndex, base.child(0), base.child(1), value);
                        if (base.child(0).kind() == ASTKind::Capture)
                            ast.function()->markCaptureByRef(base.child(0).variable());
                        break;
                    case ASTKind::GetSlice:
                        module->replace(ast, ASTKind::SetSlice, base.child(0), base.child(1), base.child(2), value);
                        if (base.child(0).kind() == ASTKind::Capture)
                            ast.function()->markCaptureByRef(base.child(0).variable());
                        break;
                    case ASTKind::GetIndices: {
                        vec<AST> indices;
                        for (AST child : base.children(1))
                            indices.push(child);
                        module->replace(ast, ASTKind::SetIndices, base.child(0), indices, value);
                        if (base.child(0).kind() == ASTKind::Capture)
                            ast.function()->markCaptureByRef(base.child(0).variable());
                        break;
                    }
                    case ASTKind::GetField:
                        module->replace(ast, ASTKind::SetField, base.child(0), base.child(1), value);
                        if (base.child(0).kind() == ASTKind::Capture)
                            ast.function()->markCaptureByRef(base.child(0).variable());
                        break;
                    case ASTKind::GetFields: {
                        vec<AST> fields;
                        for (AST child : base.children(1))
                            fields.push(child);
                        module->replace(ast, ASTKind::SetFields, base.child(0), fields, value);
                        if (base.child(0).kind() == ASTKind::Capture)
                            ast.function()->markCaptureByRef(base.child(0).variable());
                        break;
                    }
                    case ASTKind::Deref:
                        module->replace(ast, ASTKind::Store, base.child(0), value);
                        break;
                    default:
                        // We should only be doing direct assignment on variables.
                        if (base.kind() == ASTKind::Capture)
                            ast.function()->markCaptureByRef(base.variable());
                        else if (base.kind() != ASTKind::Local && base.kind() != ASTKind::Global)
                            error(module, { ast, 0 }, "Can't assign to non-variable term '", snippet(ast, 0), "'.");
                        break;
                }
            } else {
                // The rest of these are complicated, so we cheat a little bit.
                // For pre/post increment/decrement, and compound assignment,
                // we always take the address. Optimizing back out of memory
                // operations can be done at the codegen level.
                switch (base.kind()) {
                    case ASTKind::Deref:
                        ast.setChild(0, base.child(0));
                        break;
                    case ASTKind::Capture:
                        ast.function()->markCaptureByRef(base.variable());
                        fallthrough;
                    case ASTKind::Local:
                    case ASTKind::Global:
                    case ASTKind::GetIndex:
                    case ASTKind::GetSlice:
                    case ASTKind::GetIndices:
                    case ASTKind::GetField:
                    case ASTKind::GetFields:
                        ast.setChild(0, module->add(ASTKind::AddressOf, base.origin(), ast.scope(), InvalidType, base));
                        ctx.reportAddressOf(ast.child(0).node);
                        break;
                    default:
                        error(module, ast.childOrigin(0), "Can't assign to non-variable term '", snippet(ast, 0), "'.");
                        break;
                }
            }
        }
    }

    void resolveAddressOfs(Module* module, ResolutionContext& ctx) {
        for (NodeIndex n : ctx.addressOfs) {
            AST ast = module->node(n);
            AST base = ast.child(0);
            switch (base.kind()) {
                case ASTKind::GetIndex:
                    base.setKind(ASTKind::AddrIndex);
                    module->replace(ast, base);
                    if (base.child(0).kind() == ASTKind::Capture)
                        ast.function()->markCaptureByRef(base.child(0).variable());
                    break;
                case ASTKind::GetIndices:
                    base.setKind(ASTKind::AddrIndices);
                    module->replace(ast, base);
                    if (base.child(0).kind() == ASTKind::Capture)
                        ast.function()->markCaptureByRef(base.child(0).variable());
                    break;
                case ASTKind::GetField:
                    base.setKind(ASTKind::AddrField);
                    module->replace(ast, base);
                    if (base.child(0).kind() == ASTKind::Capture)
                        ast.function()->markCaptureByRef(base.child(0).variable());
                    break;
                case ASTKind::GetFields:
                    base.setKind(ASTKind::AddrFields);
                    module->replace(ast, base);
                    if (base.child(0).kind() == ASTKind::Capture)
                        ast.function()->markCaptureByRef(base.child(0).variable());
                    break;
                case ASTKind::AddrIndex:
                case ASTKind::AddrIndices:
                case ASTKind::AddrField:
                case ASTKind::AddrFields:
                case ASTKind::EnsureAddrIndex:
                case ASTKind::EnsureAddrIndices:
                case ASTKind::EnsureAddrField:
                case ASTKind::EnsureAddrFields:
                    break; // Assume these are meant to be here.
                default:
                    if (base.kind() == ASTKind::Capture)
                        ast.function()->markCaptureByRef(base.variable());
                    else if (base.kind() != ASTKind::Local && base.kind() != ASTKind::Global) {
                        auto type = module->varType();
                        ast.setChild(0, module->add(ASTKind::Bind, ast.childOrigin(0), ast.scope(), type, module->addTempNode(ast.function(), type), ast.indexedChild(0)));
                    }
                    break;
            }
        }
    }

    void resolveSplats(Module* module, ResolutionContext& ctx) {
        for (const auto& [p, c] : ctx.splats) {
            auto parent = module->node(p);
            switch (parent.kind()) {
                case ASTKind::Call:
                case ASTKind::List:
                case ASTKind::Tuple:
                case ASTKind::Construct:
                    break; // Allowed, and we don't need to fix up anything.
                case ASTKind::Paren:
                    // Splatting in a parenthetical implies it must be a tuple.
                    parent.setKind(ASTKind::Tuple);
                    break;
                case ASTKind::CallMethod:
                    if (parent.child(1).kind() == ASTKind::Splat)
                        error(module, parent.childOrigin(1), "Splat expression is not permitted as the base of a method-style call.");
                    break;
                default:
                    error(module, module->node(c).origin(), "Splatting is not permitted in this type of expression.");
                    break;
            }
        }
    }

    void resolveFunctionUses(Module* module, ResolutionContext& ctx) {
        for (auto node : ctx.functionUses) {
            auto parent = module->node(node);
            for (u32 i = 0; i < parent.arity(); i ++) {
                AST child = parent.child(i);
                if (child.kind() != ASTKind::ResolvedFunction && child.kind() != ASTKind::ResolvedOverloads)
                    continue;
                if (child.kind() == ASTKind::ResolvedFunction && !child.resolvedFunction()->isGeneric)
                    continue; // Non-overloaded, non-generic functions are allowed.
                // Bare resolved functions are allowed
                if (i == 0 && (parent.kind() == ASTKind::Call || parent.kind() == ASTKind::CallMethod))
                    continue;
                parent.setChild(i, module->add(ASTKind::EnsureFunction, parent.childOrigin(i), parent.scope(), InvalidType, child.withOrigin(parent.childOrigin(i))));
            }
        }
    }

    void validateResolution(Module* module, Function* fn, maybe<AST> parent, AST ast) {
        switch (ast.kind()) {
            case ASTKind::Ident:
            case ASTKind::Literal:
                unreachable("Found unresolved identifier node '", ast, "' in ", *parent, ".");
            case ASTKind::Stars:
                unreachable("Found stars node '", ast, "', should have broken this into subexpressions.");
            case ASTKind::GlobalTypename:
                assert(ast.typeIndex(module) != InvalidType);
                break;
            case ASTKind::Typename:
                assert(fn);
                assert(ast.typeIndex(fn) != InvalidType);
                break;
            case ASTKind::VarDecl:
                assert(ast.typeIndex() != InvalidType);
                if (isIdentifier(ast.child(1))) {
                    // Field names are allowed to go unresolved.
                    assert(ast.scope()->kind == ScopeKind::Type);
                    validateResolution(module, fn, some<AST>(ast), ast.child(0));
                    validateResolution(module, fn, some<AST>(ast), ast.child(2));
                    return;
                }
                break;
            case ASTKind::FunDecl:
                assert(ast.typeIndex() != InvalidType);
                assert(ast.type().isFunc());
                fn = ast.scope()->function;
                break;
            case ASTKind::Construct:
                assert(ast.typeIndex() != InvalidType);
                break;
            case ASTKind::AliasDecl:
                assert(ast.typeIndex() != InvalidType);
                break;
            case ASTKind::NamedDecl:
                assert(ast.typeIndex() != InvalidType);
                assert(ast.type().isNamed());
                for (u32 i = 1; i < ast.arity(); i ++)
                    validateResolution(module, fn, some<AST>(ast), ast.child(i));
                return;
            case ASTKind::NamedCaseDecl:
                assert(ast.typeIndex() != InvalidType);
                assert(ast.type().isNamed() || ast.type().isStruct());
                for (u32 i = 1; i < ast.arity(); i ++)
                    validateResolution(module, fn, some<AST>(ast), ast.child(i));
                return;
            case ASTKind::StructDecl:
            case ASTKind::StructCaseDecl:
                assert(ast.typeIndex() != InvalidType);
                assert(ast.type().isStruct() || isAtom(ast.type()));
                for (u32 i = 1; i < ast.arity(); i ++)
                    validateResolution(module, fn, some<AST>(ast), ast.child(i));
                return;
            case ASTKind::UnionDecl:
            case ASTKind::UnionCaseDecl:
                assert(ast.typeIndex() != InvalidType);
                assert(ast.type().isUnion());
                for (u32 i = 1; i < ast.arity(); i ++)
                    validateResolution(module, fn, some<AST>(ast), ast.child(i));
                return;
            case ASTKind::GetField:
            case ASTKind::Projection:
            case ASTKind::AddrField:
            case ASTKind::EnsureAddrField:
                validateResolution(module, fn, some<AST>(ast), ast.child(0));
                assert(isIdentifier(ast.child(1)) || ast.child(1).kind() == ASTKind::Unsigned);
                return;
            case ASTKind::GetFields:
            case ASTKind::AddrFields:
            case ASTKind::EnsureAddrFields:
                validateResolution(module, fn, some<AST>(ast), ast.child(0));
                for (u32 i = 1; i < ast.arity(); i ++)
                    assert(isIdentifier(ast.child(i)) || ast.child(i).kind() == ASTKind::Unsigned);
                return;
            case ASTKind::SetField:
                validateResolution(module, fn, some<AST>(ast), ast.child(0));
                assert(isIdentifier(ast.child(1)) || ast.child(1).kind() == ASTKind::Unsigned);
                validateResolution(module, fn, some<AST>(ast), ast.child(2));
                return;
            case ASTKind::SetFields:
                validateResolution(module, fn, some<AST>(ast), ast.child(0));
                for (u32 i = 1; i < ast.arity() - 1; i ++)
                    assert(isIdentifier(ast.child(i)) || ast.child(i).kind() == ASTKind::Unsigned);
                validateResolution(module, fn, some<AST>(ast), ast.child(ast.arity() - 1));
                return;
            case ASTKind::GenericFunDecl:
                return;
            case ASTKind::GenericNamedDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl:
                return;
            case ASTKind::IteratorBinding:
                validateResolution(module, fn, some<AST>(ast), ast.child(1));
                return;
            case ASTKind::RangeIncrBinding:
            case ASTKind::RangeDecrBinding:
                validateResolution(module, fn, some<AST>(ast), ast.child(0));
                validateResolution(module, fn, some<AST>(ast), ast.child(2));
                return;
            case ASTKind::For:
            case ASTKind::ForExpr:
            case ASTKind::SplatForExpr:
                for (u32 i = 0; i < ast.arity() - 1; i ++)
                    validateResolution(module, fn, some<AST>(ast), ast.child(i));
                return;
            default:
                break;
        }
        for (AST child : ast)
            validateResolution(module, fn, some<AST>(ast), child);
    }

    void validateResolution(Artifact* artifact) {
        assert(artifact->kind == ArtifactKind::ResolvedAST);
        Module* module = artifact->as<Module>();
        validateResolution(module, nullptr, none<AST>(), module->getTopLevel());
    }

    AST resolveNode(Scope* scope, AST parent, AST ast) {
        Module* module = ast.module;
        ResolutionContext ctx;
        AST resolvedNode = resolve(module, ctx, NoRefTraits, scope, some<AST>(parent), ast, ExpectValue);
        resolveLateUses(module, ctx);
        resolveAccessChains(module, ast);
        resolveAssignments(module, ctx);
        resolveAddressOfs(module, ctx);
        resolveSplats(module, ctx);
        resolveFunctionUses(module, ctx);
        return resolvedNode;
    }

    NOINLINE Artifact* resolveNamesAndTypes(Artifact* artifact) {
        assert(artifact->kind == ArtifactKind::ScopedAST);

        Module* module = artifact->as<Module>();
        module->nodeTypes.expandTo(module->ast.size(), InvalidType);
        ResolutionContext ctx;
        for (const auto& [scope, node] : module->possiblyGenericTypeImports)
            resolve(module, ctx, NoRefTraits, scope, none<AST>(), module->node(node), ExpectType);

        resolve(module, ctx, NoRefTraits, module->getTopLevel().scope(), none<AST>(), module->getTopLevel(), ExpectValue);
        resolveLateUses(module, ctx);
        resolveAccessChains(module, module->getTopLevel());
        resolveAssignments(module, ctx);
        resolveAddressOfs(module, ctx);
        resolveSplats(module, ctx);
        resolveFunctionUses(module, ctx);
        artifact->update(ArtifactKind::ResolvedAST, module);
        if UNLIKELY(config::printResolvedTree)
            module->print(module->compilation), println();
        if UNLIKELY(config::validateResolution && !artifact->hasErrors())
            validateResolution(artifact);
        return artifact;
    }
}