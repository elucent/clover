#include "clover/gen.h"
#include "clover/ast.h"
#include "clover/jitruntime.h"
#include "clover/limits.h"
#include "clover/typecheck.h"
#include "util/str.h"
#include "jasmine/capi.h"
#include "jasmine/mod.h"

namespace clover {
    struct JasmineArtifact : public ArtifactData {
        JasmineModule module;
        Module* ast; // We need to hold onto the module for the time being.

        JasmineArtifact(Artifact* artifact, JasmineModule module_in, Module* ast_in):
            ArtifactData(artifact), module(module_in) {}

        ~JasmineArtifact() {}

        maybe<const_slice<i8>> getSource() override {
            return none<const_slice<i8>>();
        }

        maybe<const_slice<u32>> getLineOffsets() override {
            return none<const_slice<u32>>();
        }

        void print(Compilation* compilation) override {
            jasmine_print_module(JasmineStdout, module);
        }

        u64 reportSize() override {
            // TODO: Report something meaningful here.
            return 0;
        }
    };

    struct GenerationContext {
        JasmineBuilder builder;
        Module* module;
        JasmineModule output;
        vec<JasmineType> types;
        maybe<JasmineAssembly> assembly;

        struct FunctionState {
            Function* function;
            JasmineFunction output;
            JasmineBlock block;
            JasmineBlock coReturn;
            JasmineOperand coReturnValue;
            JasmineOperand closure;
            JasmineType closureType;
            vec<JasmineBlock>* yieldContinuations;
            u32 firstLocal;
        };
        vec<FunctionState> callStack;

        struct LoopState {
            NodeIndex loop;
            JasmineBlock continueTarget;
            JasmineBlock breakTarget;
        };
        vec<LoopState> loopStack;

        vec<JasmineOperand> locals;
        bool isUnreachable = false;

        u32 anonArrayId = 0;

        GenerationContext(JasmineBuilder builder_in, Module* module_in, JasmineModule output_in):
            builder(builder_in), module(module_in), output(output_in) {
            auto sys = module->types;
            types.expandTo(sys->typeList.size(), JASMINE_INVALID_TYPE);
        }

        JasmineEdge addEdge(JasmineBlock from, JasmineBlock to) {
            return jasmine_add_edge(callStack.back().output, from, to);
        }

        JasmineEdge addEdgeTo(JasmineBuilder builder, JasmineBlock to) {
            return jasmine_add_edge(jasmine_current_function(builder), jasmine_current_block(builder), to);
        }

        JasmineEdge addEdgeTo(JasmineBlock to) {
            return addEdge(jasmine_current_block(builder), to);
        }

        JasmineBlock addBlock() {
            return jasmine_add_block(callStack.back().output);
        }

        u32 nextAnonArrayId() {
            return anonArrayId ++;
        }

        TypeIndex assignTags(Type type, TypeIndex tag) {
            // Takes the next available tag, returns the next available tag
            // after assigning tags to each of the union cases.
            assert(type.isUnion());
            auto unionType = type.asUnion();
            for (u32 i = 0; i < unionType.count(); i ++) {
                Type caseType = unionType.caseType(i);
                if (caseType.isUnion())
                    tag = assignTags(caseType, tag);
                else if (caseType.isStruct())
                    caseType.asStruct().setTypeTag(tag ++);
                else if (caseType.isNamed())
                    caseType.asNamed().setTypeTag(tag ++);
            }
            return tag;
        }

        void ensureTypeTag(Type type) {
            type = expand(type);
            bool hasTag = true;
            if (type.isNamed())
                hasTag = type.asNamed().typeTag() != InvalidType;
            else if (type.isStruct())
                hasTag = type.asStruct().typeTag() != InvalidType;
            else if (type.isUnion()) {
                assert(type.asUnion().count() > 0);
                return ensureTypeTag(type.asUnion().caseType(0));
            }
            if (!hasTag) {
                Type parent = parentType(type);
                while (isCase(parent))
                    parent = parentType(parent);
                assignTags(parent, 0);
            }
        }

        inline bool isEmptyType(Type type) {
            type = expand(type);
            switch (type.kind()) {
                case TypeKind::Primitive:
                    return type == Void;
                case TypeKind::Named:
                    return isEmptyType(type.asNamed().innerType());
                case TypeKind::Struct:
                    return type.asStruct().count() == 0;
                case TypeKind::Tuple:
                    return type.asTuple().count() == 0;
                case TypeKind::Array:
                    return type.asArray().length() == 0;
                case TypeKind::Function:
                    return type.asFunc().isKnownFunction()
                        && !type.asFunc().knownFunction()->isCoroutine
                        && type.asFunc().knownFunction()->captures.size() == 0;
                default:
                    return false;
            }
        }

        inline bool isSizeZeroType(Type type) {
            type = expand(type);
            return isEmptyType(type) && !isCase(type);
        }

        JasmineType costateType() {
            // This is the type used to signify the resumption state of a coroutine.
            return JASMINE_TYPE_I32;
        }

        JasmineType coroutineType(Type returnType) {
            array<JasmineType, 2> fields = {
                costateType(), lower(returnType)
            };
            return jasmine_make_struct_type(output, fields.begin(), fields.size());
        }

        JasmineType lowerType(Type type) {
            if (type.index < ReservedTypes::NumReservedTypes) switch (u8(type.index)) {
                case U8: return JASMINE_TYPE_U8;
                case U16: return JASMINE_TYPE_U16;
                case U32: return JASMINE_TYPE_U32;
                case U64: return JASMINE_TYPE_U64;
                case I8: return JASMINE_TYPE_I8;
                case I16: return JASMINE_TYPE_I16;
                case I32: return JASMINE_TYPE_I32;
                case I64: return JASMINE_TYPE_I64;
                case F32: return JASMINE_TYPE_F32;
                case F64: return JASMINE_TYPE_F64;
                case Bool: return JASMINE_TYPE_BOOL;
                case Char: return JASMINE_TYPE_U32;
                case Void: return JASMINE_TYPE_VOID;
                case String: {
                    JasmineType types[2] = { JASMINE_TYPE_PTR, JASMINE_TYPE_U64 };
                    return jasmine_make_struct_type(output, types, 2);
                }
                default:
                    unreachable("Can't lower type ", type);
            }
            switch (type.kind()) {
                case TypeKind::Pointer:
                    return JASMINE_TYPE_PTR;
                case TypeKind::Slice: {
                    JasmineType types[2] = { JASMINE_TYPE_PTR, JASMINE_TYPE_U64 };
                    return jasmine_make_struct_type(output, types, 2);
                }
                case TypeKind::Array: {
                    JasmineType element = lower(type.asArray().elementType());
                    return jasmine_make_array_type(output, element, type.asArray().length());
                }
                case TypeKind::Tuple: {
                    vec<JasmineType> elements;
                    for (u32 i = 0; i < type.asTuple().count(); i ++) {
                        Type field = type.asTuple().fieldType(i);
                        if (!isEmptyType(field))
                            elements.push(lower(field));
                    }
                    return jasmine_make_struct_type(output, elements.data(), elements.size());
                }
                case TypeKind::Struct: {
                    vec<JasmineType> elements;
                    auto structType = type.asStruct();
                    if (structType.isCase()) {
                        ensureTypeTag(type);
                        elements.push(tagType());
                    }
                    for (u32 i = 0; i < structType.count(); i ++) {
                        Type field = expand(structType.fieldType(i));
                        if (!isEmptyType(field))
                            elements.push(lower(field));
                    }
                    return jasmine_make_struct_type(output, elements.data(), elements.size());
                }
                case TypeKind::Named: {
                    auto namedType = type.asNamed();
                    JasmineType element = lower(namedType.innerType());
                    if (namedType.isCase()) {
                        ensureTypeTag(type);
                        JasmineType elements[2];
                        elements[0] = tagType();
                        if (namedType.innerType() == Void)
                            return jasmine_make_struct_type(output, elements, 1);
                        elements[1] = element;
                        return jasmine_make_struct_type(output, elements, 2);
                    }
                    return jasmine_make_struct_type(output, &element, 1);
                }
                case TypeKind::Union: {
                    auto unionType = type.asUnion();
                    vec<JasmineType> elements;
                    for (u32 i = 0; i < unionType.count(); i ++) {
                        Type element = unionType.caseType(i);
                        if (!isSizeZeroType(element))
                            elements.push(lower(element));
                    }
                    return jasmine_make_union_type(output, elements.data(), elements.size());
                }
                case TypeKind::Function: {
                    if (type.asFunc().isKnownFunction()) {
                        vec<JasmineType> types;
                        if (type.asFunc().knownFunction()->isCoroutine)
                            types.push(costateType(), lower(expand(type.asFunc().returnType())));
                        if (type.asFunc().knownFunction()->captures.size()) {
                            for (const auto& capture : type.asFunc().knownFunction()->captures)
                                types.push(capture.byRef ? JASMINE_TYPE_PTR : lowerType(expand(module->types, capture.type)));
                        }
                        return types.size() ? jasmine_make_struct_type(output, types.data(), types.size()) : JASMINE_TYPE_VOID;
                    }
                    vec<JasmineType> elements;
                    for (u32 i = 0; i < type.asFunc().parameterCount(); i ++) {
                        Type parameter = type.asFunc().parameterType(i);
                        if (!isEmptyType(parameter))
                            elements.push(lower(parameter));
                    }
                    elements.push(JASMINE_TYPE_PTR); // If it's not a known function, assume we need to take a closure too.
                    array<JasmineType, 2> types = {
                        jasmine_make_function_type(output, elements.data(), elements.size(), lower(type.asFunc().returnType())),
                        JASMINE_TYPE_PTR
                    };
                    return jasmine_make_struct_type(output, types.begin(), 2);
                }
                default:
                    unreachable("Can't lower type ", type);
            }
        }

        JasmineType lowerType(TypeIndex type) {
            return lowerType(module->types->get(type));
        }

        JasmineType fpowType = JASMINE_INVALID_TYPE;
        JasmineType ipowType = JASMINE_INVALID_TYPE;
        JasmineType upowType = JASMINE_INVALID_TYPE;

        JasmineType getFpowType() {
            if (fpowType.index != JASMINE_INVALID_TYPE.index)
                return fpowType;
            JasmineType args[2] = { JASMINE_TYPE_F64, JASMINE_TYPE_F64 };
            return fpowType = jasmine_make_function_type(output, args, 2, JASMINE_TYPE_F64);
        }

        JasmineType getIpowType() {
            if (ipowType.index != JASMINE_INVALID_TYPE.index)
                return ipowType;
            JasmineType args[2] = { JASMINE_TYPE_I64, JASMINE_TYPE_I64 };
            return ipowType = jasmine_make_function_type(output, args, 2, JASMINE_TYPE_I64);
        }

        JasmineType getUpowType() {
            if (upowType.index != JASMINE_INVALID_TYPE.index)
                return upowType;
            JasmineType args[2] = { JASMINE_TYPE_U64, JASMINE_TYPE_U64 };
            return upowType = jasmine_make_function_type(output, args, 2, JASMINE_TYPE_U64);
        }

        JasmineType memoryAllocType = JASMINE_INVALID_TYPE;
        JasmineType memoryFreeType = JASMINE_INVALID_TYPE;

        JasmineType getMemoryAllocType() {
            if (memoryAllocType.index != JASMINE_INVALID_TYPE.index)
                return memoryAllocType;
            return memoryAllocType = jasmine_make_function_type(output, &JASMINE_TYPE_U64, 1, JASMINE_TYPE_PTR);
        }

        JasmineType getMemoryFreeType() {
            if (memoryFreeType.index != JASMINE_INVALID_TYPE.index)
                return memoryFreeType;
            return memoryFreeType = jasmine_make_function_type(output, &JASMINE_TYPE_PTR, 1, JASMINE_TYPE_VOID);
        }

        void enter(Function* function, JasmineFunction output) {
            if (callStack.size())
                callStack.back().block = jasmine_current_block(builder);
            callStack.push({ function, output, JASMINE_INVALID_BLOCK, JASMINE_INVALID_BLOCK, JASMINE_INVALID_OPERAND, JASMINE_INVALID_OPERAND, JASMINE_INVALID_TYPE, nullptr, locals.size() });
            locals.expandBy(function ? function->locals.size() : module->globals.size(), JASMINE_INVALID_OPERAND);
            jasmine_builder_set_function(builder, output);
        }

        void leave() {
            auto state = callStack.pop();
            Function* function = state.function;
            JasmineFunction outputFunc = state.output;
            if (assembly)
                jasmine_compile_function_only(*assembly, outputFunc, module->compilation->optimizationLevel, true);
            locals.shrinkBy(function ? function->locals.size() : 0);
            if (callStack.size() > 0) {
                jasmine_builder_set_function(builder, callStack.back().output);
                jasmine_builder_set_block(builder, callStack.back().block);
            }
            isUnreachable = false;
        }

        void setClosure(JasmineOperand operand, JasmineType type) {
            assert(callStack.size());
            callStack.back().closure = operand;
            callStack.back().closureType = type;
        }

        JasmineType closureType() {
            assert(callStack.size());
            assert(callStack.back().closure.bits != JASMINE_INVALID_OPERAND.bits);
            return callStack.back().closureType;
        }

        JasmineOperand closure() {
            assert(callStack.size());
            assert(callStack.back().closure.bits != JASMINE_INVALID_OPERAND.bits);
            return callStack.back().closure;
        }

        void beginLoop(AST loop, JasmineBlock continueTarget, JasmineBlock breakTarget) {
            loopStack.push({ loop.node, continueTarget, breakTarget });
        }

        JasmineBlock currentContinueTarget() {
            assert(loopStack.size());
            assert(!isUnreachable);
            return loopStack.back().continueTarget;
        }

        JasmineBlock currentBreakTarget() {
            assert(loopStack.size());
            assert(!isUnreachable);
            return loopStack.back().breakTarget;
        }

        void endLoop() {
            assert(loopStack.size());
            loopStack.pop();
        }

        JasmineType lower(Type t) {
            t = expand(t);
            types.expandTo(t.index + 1, JASMINE_INVALID_TYPE);
            if (types[t.index].index == JASMINE_INVALID_TYPE.index)
                return types[t.index] = lowerType(t);
            return types[t.index];
        }

        JasmineType lower(TypeIndex t) {
            return lower(module->types->get(t));
        }

        void setAssembly(JasmineAssembly as) {
            assembly = some<JasmineAssembly>(as);
        }

        Function* func() {
            return callStack.back().function;
        }

        JasmineOperand local(u32 i) {
            if (locals[callStack.back().firstLocal + i].bits == JASMINE_INVALID_OPERAND.bits) {
                #ifndef RELEASE
                    auto name = module->str(func() ? func()->locals[i].name : module->globals[i].name);
                    i8 buffer[64];
                    auto fmt = prints({ buffer, 64 }, name, '_', i);
                    return locals[callStack.back().firstLocal + i] = jasmine_variable_with_name(jasmine_current_function(builder), fmt.data(), fmt.size());
                #else
                    return locals[callStack.back().firstLocal + i] = jasmine_variable(jasmine_current_function(builder));
                #endif
            }
            return locals[callStack.back().firstLocal + i];
        }

        JasmineOperand global(u32 i) {
            return staticref(module->str(module->globals[i].name));
        }

        JasmineValue globalValue(u32 i) {
            return staticrefValue(module->str(module->globals[i].name));
        }

        void setLocal(u32 i, JasmineOperand operand) {
            locals[callStack.back().firstLocal + i] = operand;
        }

        JasmineOperand imm(i64 i) {
            return jasmine_imm(jasmine_current_function(builder), i);
        }

        JasmineOperand f32imm(f32 f) {
            return jasmine_f32(jasmine_current_function(builder), f);
        }

        JasmineOperand f64imm(f64 f) {
            return jasmine_f64(jasmine_current_function(builder), f);
        }

        JasmineOperand sizeOf(JasmineType type) {
            return jasmine_sizeof(jasmine_current_function(builder), type);
        }

        JasmineOperand sizeOf(Type type) {
            return sizeOf(lower(type));
        }

        JasmineOperand temp() {
            return jasmine_variable(callStack.back().output);
        }

        JasmineOperand funcref(const_slice<i8> name) {
            return jasmine_function_ref(jasmine_current_function(builder), name.data(), name.size());
        }

        JasmineOperand funcref(Symbol name) {
            return funcref(module->str(name));
        }

        JasmineOperand dataref(const_slice<i8> name) {
            return jasmine_data_ref(jasmine_current_function(builder), name.data(), name.size());
        }

        JasmineOperand staticref(const_slice<i8> name) {
            return jasmine_static_ref(jasmine_current_function(builder), name.data(), name.size());
        }

        JasmineValue funcrefValue(const_slice<i8> name) {
            return jasmine_function_ref_value(output, name.data(), name.size());
        }

        JasmineValue datarefValue(const_slice<i8> name) {
            return jasmine_data_ref_value(output, name.data(), name.size());
        }

        JasmineValue staticrefValue(const_slice<i8> name) {
            return jasmine_static_ref_value(output, name.data(), name.size());
        }

        JasmineType sizeType() const {
            return JASMINE_TYPE_U64;
        }

        JasmineType tagType() const {
            return JASMINE_TYPE_U32;
        }

        Symbol defineAtom(Type atom) {
            bool hasTag = isCase(atom);
            if (hasTag)
                ensureTypeTag(atom);

            array<i8, 256> buffer;
            slice<i8> target = buffer;
            target = format(target, ".atom.");
            target = mangleType(target, atom);
            auto name = buffer[{0, 256 - target.size()}];
            jasmine_define_static(output, tagType(), name.data(), name.size(), jasmine_integer_value(output, tagType(), hasTag ? atom.asNamed().typeTag() : 0));
            auto sym = module->sym(name);
            atoms.put(atom.index, sym);
            return sym;
        }

        JasmineOperand atomRef(Type atom) {
            auto it = atoms.find(atom.index);
            if (it != atoms.end())
                return staticref(module->str(it->value));
            auto name = defineAtom(atom);
            return staticref(module->str(name));
        }

        JasmineValue atomRefValue(Type atom) {
            auto it = atoms.find(atom.index);
            if (it != atoms.end())
                return staticrefValue(module->str(it->value));
            auto name = defineAtom(atom);
            return staticrefValue(module->str(name));
        }

        JasmineOperand emptyRef(Type type) {
            if (isAtom(type))
                return atomRef(type);
            return jasmine_imm(jasmine_current_function(builder), 0);
        }

        map<TypeIndex, Symbol> atoms;

        JasmineOperand stringRef(Symbol string) {
            auto it = strings.find(string);
            if (it != strings.end())
                return dataref(module->str(it->value));
            auto str = module->str(string);
            i8 buffer[64];
            auto name = prints({ buffer, 64 }, ".str.", module->compilation->staticDataEntries ++);
            jasmine_define_data(output, jasmine_make_array_type(output, JASMINE_TYPE_I8, str.size()), name.data(), name.size(), jasmine_i8_array_value(output, (const int8_t*)str.data(), str.size()));
            strings.put(string, module->sym(name));
            return dataref(name);
        }

        JasmineValue stringRefValue(Symbol string) {
            auto it = strings.find(string);
            if (it != strings.end())
                return datarefValue(module->str(it->value));
            auto str = module->str(string);
            i8 buffer[64];
            auto name = prints({ buffer, 64 }, ".str.", module->compilation->staticDataEntries ++);
            jasmine_define_data(output, jasmine_make_array_type(output, JASMINE_TYPE_I8, str.size()), name.data(), name.size(), jasmine_i8_array_value(output, (const int8_t*)str.data(), str.size()));
            strings.put(string, module->sym(name));
            return datarefValue(name);
        }

        map<Symbol, Symbol> strings;

        slice<i8> mangleNamedType(slice<i8> target, Scope* scope, Symbol name, TypeSystem* types, const_slice<TypeIndex> typeParameters) {
            while (scope->parent) {
                if (scope->kind == ScopeKind::Namespace) {
                    Namespace* ns = scope->module->node(scope->owner).child(0).resolvedNamespace();
                    NamespaceTree* node = ns->node;
                    vec<Symbol, 8> nsPath;
                    while (node) {
                        nsPath.push(node->name);
                        node = node->parent;
                    }
                    while (nsPath.size())
                        target = format(target, scope->module->str(nsPath.pop()), '.');
                    break;
                }
                scope = scope->parent;
            }
            target = format(target, scope->module->str(name));
            if (typeParameters.size()) {
                target = format(target, '(');
                for (u32 i = 0; i < typeParameters.size(); i ++) {
                    target = format(target, i > 0 ? "," : "");
                    target = mangleType(target, expand(types->get(typeParameters[i])));
                }
                target = format(target, ')');
            }
            return target;
        }

        slice<i8> mangleType(slice<i8> target, Type type) {
            type = expand(type);
            switch (type.kind()) {
                case TypeKind::Numeric:
                case TypeKind::Primitive:
                    return format(target, type);
                case TypeKind::Pointer:
                    target = format(mangleType(target, type.asPtr().elementType()), "*");
                    if (type.asPtr().traits() & Own)
                        target = format(target, "own");
                    if (type.asPtr().traits() & Uninit)
                        target = format(target, "uninit");
                    return target;
                case TypeKind::Slice:
                    target = format(mangleType(target, type.asSlice().elementType()), "[]");
                    if (type.asSlice().traits() & Own)
                        target = format(target, "own");
                    if (type.asSlice().traits() & Uninit)
                        target = format(target, "uninit");
                    return target;
                case TypeKind::Array:
                    return format(mangleType(target, type.asArray().elementType()), "[", type.asArray().length(), "]");
                case TypeKind::Tuple:
                    target = format(target, "(");
                    for (u32 i = 0; i < type.asTuple().count(); i ++) {
                        if (i > 0) target = format(target, ",");
                        target = mangleType(target, type.asTuple().fieldType(i));
                    }
                    return format(target, ")");
                case TypeKind::Function:
                    target = mangleType(target, type.asFunc().returnType());
                    target = format(target, "(");
                    for (u32 i = 0; i < type.asFunc().parameterCount(); i ++) {
                        if (i > 0) target = format(target, ",");
                        target = mangleType(target, type.asFunc().parameterType(i));
                    }
                    if (type.asFunc().isKnownFunction())
                        target = format(target, type.asFunc().parameterCount() ? ",@" : "@", type.types->compilation->str(mangledName(type.asFunc().knownFunction()->module, type.asFunc().knownFunction())));
                    target = format(target, ")");
                    if (type.asFunc().isOwn())
                        target = format(target, "own");
                    return target;
                case TypeKind::Struct: {
                    if (type.asStruct().isCase()) {
                        target = mangleType(target, type.asStruct().parentType());
                        // Case types can't have their own type parameters, so
                        // we can safely assume they'll just mangle to their
                        // own names.
                        return format(target, '.', module->str(type.asStruct().name()));
                    }
                    vec<TypeIndex> params;
                    forEachTypeParameter(type, [&](Type t) {
                        params.push(t.index);
                    });
                    return mangleNamedType(target, type.asStruct().scope(), type.asStruct().name(), type.types, params);
                }
                case TypeKind::Named: {
                    if (type.asNamed().isCase()) {
                        target = mangleType(target, type.asNamed().parentType());
                        // Case types can't have their own type parameters, so
                        // we can safely assume they'll just mangle to their
                        // own names.
                        return format(target, '.', module->str(type.asNamed().name()));
                    }
                    vec<TypeIndex> params;
                    forEachTypeParameter(type, [&](Type t) {
                        params.push(t.index);
                    });
                    return mangleNamedType(target, type.asNamed().scope(), type.asNamed().name(), type.types, params);
                }
                case TypeKind::Union: {
                    if (type.asUnion().isCase()) {
                        target = mangleType(target, type.asUnion().parentType());
                        // Case types can't have their own type parameters, so
                        // we can safely assume they'll just mangle to their
                        // own names.
                        return format(target, '.', module->str(type.asUnion().name()));
                    }
                    vec<TypeIndex> params;
                    forEachTypeParameter(type, [&](Type t) {
                        params.push(t.index);
                    });
                    return mangleNamedType(target, type.asUnion().scope(), type.asUnion().name(), type.types, params);
                }
                default:
                    unreachable("Should not be mangling type ", type);
            }
        }

        slice<i8> mangleScope(slice<i8> target, Scope* scope) {
            vec<Scope*> scopes;
            while (scope->parent && scope->kind != ScopeKind::TopLevel) {
                scopes.push(scope);
                scope = scope->parent;
            }
            scopes.push(scope);
            for (Scope* scope : reversed(scopes)) {
                if (scope != scopes.back())
                    target = format(target, '.');
                switch (scope->kind) {
                    case ScopeKind::TopLevel:
                        target = format(target, scope->module->str(scope->module->name));
                        break;
                    case ScopeKind::Function:
                        if (!scope->function->isInstantiation && scope->function->name != InvalidSymbol)
                            target = format(target, scope->module->str(scope->function->name));
                        else
                            target = format(target, scope->globalIndex);
                        break;
                    case ScopeKind::Type:
                        target = mangleType(target, scope->module->node(scope->owner).type());
                        break;
                    default:
                        target = format(target, scope->globalIndex);
                        break;
                }
            }
            return target;
        }

        Symbol mangledName(Module* module, Function* function) {
            if (function->mangledName != InvalidSymbol)
                return function->mangledName;

            assert(!function->intrinsic);
            i8 buffer[1024];
            slice<i8> target = { buffer, 1024 };

            Scope* scope = function->module->node(function->decl).scope();
            if (!module->noMangling && !function->noMangling) while (scope->parent) {
                if (scope->kind == ScopeKind::Namespace) {
                    Namespace* ns = scope->module->node(scope->owner).child(0).resolvedNamespace();
                    NamespaceTree* node = ns->node;
                    vec<Symbol, 8> nsPath;
                    while (node) {
                        nsPath.push(node->name);
                        node = node->parent;
                    }
                    while (nsPath.size())
                        target = format(target, module->str(nsPath.pop()), '.');
                    break;
                }
                scope = scope->parent;
            }

            if (function->name == InvalidSymbol)
                target = format(target, "<fun", function->anonymousIndex, '>');
            else
                target = format(target, module->str(function->name));

            if (!module->noMangling && !function->noMangling) {
                // Parameters first.
                target = format(target, "(");
                Type type = function->type();
                assert(type.isFunc());
                for (u32 i = 0; i < type.asFunc().parameterCount(); i ++) {
                    if (i > 0) target = format(target, ",");
                    target = mangleType(target, type.asFunc().parameterType(i));
                }
                target = format(target, ")");

                // Next, and often finally, the return type.
                target = mangleType(target, type.asFunc().returnType());

                if (function->isInstantiation) {
                    // First we add an annotation indicating where this function
                    // was instantiated.
                    target = format(target, '@');
                    target = mangleScope(target, function->methodScope);

                    // For generic functions, we append a hash of the initial
                    // template's source structure. This is a mitigation against a
                    // niche but potentially nasty linking issue, where if two
                    // generic function instantiations in two different compilation
                    // units happen to have the same name and type, their symbols
                    // will overlap, and since they're weak, they can wind up
                    // linking to each other and violating encapsulation. By using
                    // a structural hash, we can continue to allow potential
                    // deduplication of instantiations of the same function, while
                    // not removing instantiations of distinct functions with the
                    // same name.
                    target = format(target, '-', hex(function->generic->computeHash(), 16));
                }
            }
            function->mangledName = module->sym(const_slice<i8>{ buffer, 1024 - target.size() });
            return function->mangledName;
        }

        u32 expressionDepth = 0;
    };

    inline bool isStaticVar(AST ast) {
        return ast.kind() == ASTKind::Global && ast.module->globals[ast.variable()].kind != VariableKind::Temp;
    }

    inline bool isNonStaticVar(AST ast) {
        return ast.kind() == ASTKind::Local
            || (ast.kind() == ASTKind::Global && ast.module->globals[ast.variable()].kind == VariableKind::Temp);
    }

    struct ExpressionDepthScope {
        GenerationContext& ctx;
        bool didActuallyRun;
        inline ExpressionDepthScope(GenerationContext& ctx_in, bool actuallyRun): ctx(ctx_in), didActuallyRun(actuallyRun) {
            if (actuallyRun)
                ctx.expressionDepth ++;
        }

        inline ~ExpressionDepthScope() {
            if (didActuallyRun)
                ctx.expressionDepth --;
        }
    };

    struct AccessBase {
        enum Kind {
            Local,
            Global,
            Capture
        };
        Kind kind;
        union {
            JasmineOperand operand;
            struct { u32 id : 31, byRef : 1; };
        };

        static AccessBase local(JasmineOperand operand) {
            assert(!jasmine_is_static_ref(operand));
            return { .kind = Local, .operand = operand };
        }

        static AccessBase global(JasmineOperand operand) {
            assert(jasmine_is_static_ref(operand));
            return { .kind = Global, .operand = operand };
        }

        static AccessBase capture(u32 i, bool byRef) {
            return { .kind = Capture, .id = i, .byRef = byRef };
        }
    };

    JasmineOperand generateGetSlice(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, maybe<JasmineOperand> low, maybe<JasmineOperand> high, Type* sliceType = nullptr);

    JasmineOperand coerce(GenerationContext& genCtx, JasmineBuilder builder, Type destType, Type srcType, JasmineOperand operand) {
        destType = expand(destType);
        srcType = expand(srcType);

        if (destType.index == JASMINE_TYPE_VOID.index)
            return operand;
        if (destType != srcType) {
            JasmineOperand result;
            switch (destType.kind()) {
                case TypeKind::Union: {
                    assert(isCase(srcType));
                    result = genCtx.temp();
                    auto loweredUnion = genCtx.lower(destType);
                    jasmine_append_var(builder, loweredUnion, result);
                    auto ptr = genCtx.temp();
                    jasmine_append_addr(builder, loweredUnion, ptr, result);
                    jasmine_append_store(builder, genCtx.lower(srcType), ptr, operand);
                    break;
                }

                case TypeKind::Function: {
                    assert(srcType.isFunc());
                    assert(srcType.asFunc().isKnownFunction());
                    result = genCtx.temp();
                    auto loweredFunc = genCtx.lower(destType);
                    jasmine_append_var(builder, loweredFunc, result);
                    jasmine_append_set_field(builder, loweredFunc, result, 0, genCtx.funcref(genCtx.mangledName(genCtx.module, srcType.asFunc().knownFunction())));
                    if (srcType.asFunc().knownFunction()->captures.size()) {
                        auto closure = genCtx.temp();
                        auto func = srcType.asFunc().knownFunction();
                        JasmineOperand closureSrc = ::load<JasmineOperand>(&func->jasmineClosureVar);
                        jasmine_append_addr(builder, genCtx.lower(srcType), closure, operand);
                        jasmine_append_set_field(builder, loweredFunc, result, 1, closure);
                    }
                    break;
                }

                case TypeKind::Pointer:
                    result = operand;
                    break;

                case TypeKind::Slice:
                    if (srcType.isSlice()) {
                        result = operand;
                        break;
                    }
                    return generateGetSlice(genCtx, builder, srcType, AccessBase::local(operand), none<JasmineOperand>(), none<JasmineOperand>());

                default:
                    if (destType == Void) {
                        result = operand;
                        break;
                    }
                    if (srcType.isNum() && destType.isNum() && false) {
                        // Skip generating conversions between integers of the
                        // same bit count. This should always be a no-op, and
                        // avoiding the conversion up front helps save the
                        // backend some work.
                        if (!srcType.asNum().isFloat() && !destType.asNum().isFloat() && srcType.asNum().bitCount() == destType.asNum().bitCount()) {
                            result = operand;
                            break;
                        }
                    }
                    result = genCtx.temp();
                    jasmine_append_convert(builder, genCtx.lower(destType), result, genCtx.lower(srcType), operand);
                    break;
            }
            return result;
        }
        return operand;
    }

    JasmineOperand generate(GenerationContext& genCtx, JasmineBuilder builder, AST ast, Type destType);

    JasmineOperand generateUnary(GenerationContext& genCtx, JasmineBuilder builder, AST ast, Type destType, void (*builder_func)(JasmineBuilder, JasmineType, JasmineOperand, JasmineOperand)) {
        JasmineType resultType = genCtx.lower(typeOf(ast));
        JasmineOperand value = generate(genCtx, builder, ast.child(0), typeOf(ast));
        JasmineOperand result = genCtx.temp();
        builder_func(builder, resultType, result, value);
        return coerce(genCtx, builder, destType, typeOf(ast), result);
    }

    JasmineOperand generateBinary(GenerationContext& genCtx, JasmineBuilder builder, AST ast, Type destType, void (*builder_func)(JasmineBuilder, JasmineType, JasmineOperand, JasmineOperand, JasmineOperand)) {
        JasmineType resultType = genCtx.lower(typeOf(ast));
        JasmineOperand lhs = generate(genCtx, builder, ast.child(0), typeOf(ast));
        JasmineOperand rhs = generate(genCtx, builder, ast.child(1), typeOf(ast));
        JasmineOperand result = genCtx.temp();
        builder_func(builder, resultType, result, lhs, rhs);
        return coerce(genCtx, builder, destType, typeOf(ast), result);
    }

    JasmineOperand generateGetTag(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, Type destType);

    JasmineOperand generateCompare(GenerationContext& genCtx, JasmineBuilder builder, AST ast, Type destType, void (*builder_func)(JasmineBuilder, JasmineType, JasmineOperand, JasmineOperand, JasmineOperand)) {
        Type operandType = typeOf(ast, 0);
        JasmineType loweredType = genCtx.lower(operandType);
        JasmineOperand lhs = generate(genCtx, builder, ast.child(0), operandType);
        JasmineOperand rhs = generate(genCtx, builder, ast.child(1), operandType);
        if (isAtomOnly(operandType)) {
            assert(ast.kind() == ASTKind::Equal || ast.kind() == ASTKind::NotEqual);
            if (!operandType.isUnion() && !isCase(operandType)) {
                // Tautological - return true.
                return genCtx.imm(1);
            }
            lhs = generateGetTag(genCtx, builder, operandType, AccessBase::local(lhs), genCtx.module->u32Type());
            rhs = generateGetTag(genCtx, builder, operandType, AccessBase::local(rhs), genCtx.module->u32Type());
            loweredType = genCtx.tagType();
            // Fall through.
        }
        JasmineOperand result = genCtx.temp();
        builder_func(builder, loweredType, result, lhs, rhs);
        assert(typeOf(ast) == ast.module->boolType());
        return result;
    }

    Type typeForExp(Type type) {
        auto numType = type.asNum();
        if (numType.isFloat())
            return type.types->get(F64);
        if (numType.isSigned())
            return type.types->get(I64);
        return type.types->get(U64);
    }

    struct CallExpInfo {
        Type type;
        JasmineType funcType;
        JasmineOperand callee;
    };

    CallExpInfo getCallExpInfo(GenerationContext& genCtx, Type expType) {
        auto numType = expType.asNum();
        if (numType.isFloat())
            return { expType.types->get(F64), genCtx.getFpowType(), genCtx.funcref(cstring("math.pow(f64)")) };
        if (numType.isSigned())
            return { expType.types->get(I64), genCtx.getIpowType(), genCtx.funcref(cstring("math.pow(i64)")) };
        return { expType.types->get(U64), genCtx.getUpowType(), genCtx.funcref(cstring("math.pow(u64)")) };
    }

    JasmineOperand generateExp(GenerationContext& genCtx, JasmineBuilder builder, AST lhs, AST rhs, Type expType, Type destType) {
        Module* module = lhs.module;

        auto result = genCtx.temp();
        CallExpInfo info = getCallExpInfo(genCtx, expType);
        JasmineOperand args[2];
        args[0] = generate(genCtx, builder, lhs, info.type);
        args[1] = generate(genCtx, builder, rhs, info.type);
        jasmine_append_call(builder, info.funcType, result, info.callee, args, 2);
        return coerce(genCtx, builder, destType, info.type, result);
    }

    JasmineOperand generateExpAssignment(GenerationContext& genCtx, JasmineBuilder builder, AST ast) {
        Type pointerType = typeOf(ast, 0);
        assert(pointerType.isPtr());
        Type elementType = pointerType.asPtr().elementType();
        JasmineType resultType = genCtx.lower(elementType);

        CallExpInfo info = getCallExpInfo(genCtx, elementType);
        Type varType = typeOf(ast.child(0), 0);
        bool lhsNeedsCoerce = varType != info.type;
        if (ast.child(0).kind() == ASTKind::AddressOf && isNonStaticVar(ast.child(0).child(0))) {
             // In this specific (but probably extremely common case) we want to
            // avoid memory operations and turn this into a single instruction.
            JasmineOperand var = genCtx.local(ast.child(0).child(0).variable());
            JasmineOperand args[2];
            args[0] = var;
            args[1] = generate(genCtx, builder, ast.child(1), info.type);
            if (lhsNeedsCoerce) {
                args[0] = genCtx.temp();
                jasmine_append_convert(builder, genCtx.lower(info.type), args[0], genCtx.lower(varType), var);
            }
            jasmine_append_call(builder, info.funcType, args[0], info.callee, args, 2);
            if (lhsNeedsCoerce)
                jasmine_append_convert(builder, genCtx.lower(varType), var, genCtx.lower(info.type), args[0]);
        } else {
            JasmineOperand lhs = generate(genCtx, builder, ast.child(0), typeOf(ast, 0));
            JasmineOperand args[2];
            JasmineOperand varTemp = genCtx.temp();
            args[0] = varTemp;
            args[1] = generate(genCtx, builder, ast.child(1), elementType);
            jasmine_append_load(builder, resultType, args[0], lhs);
            if (lhsNeedsCoerce) {
                args[0] = genCtx.temp(); // New temp for wider size.
                jasmine_append_convert(builder, genCtx.lower(info.type), args[0], genCtx.lower(varType), varTemp);
            }
            jasmine_append_call(builder, info.funcType, args[0], info.callee, args, 2);
            if (lhsNeedsCoerce)
                jasmine_append_convert(builder, genCtx.lower(varType), varTemp, genCtx.lower(info.type), args[0]);
            jasmine_append_store(builder, resultType, lhs, varTemp);
        }
        return JASMINE_INVALID_OPERAND;
    }

    JasmineOperand generateCompoundAssignment(GenerationContext& genCtx, JasmineBuilder builder, AST ast, void (*builder_func)(JasmineBuilder, JasmineType, JasmineOperand, JasmineOperand, JasmineOperand)) {
        Type pointerType = typeOf(ast, 0);
        assert(pointerType.isPtr());
        Type elementType = expand(pointerType.asPtr().elementType());
        JasmineType resultType = genCtx.lower(elementType);

        if (ast.child(0).kind() == ASTKind::AddressOf && isNonStaticVar(ast.child(0).child(0))) {
            // In this specific (but probably extremely common case) we want to
            // avoid memory operations and turn this into a single instruction.
            JasmineOperand lhs = genCtx.local(ast.child(0).child(0).variable());
            JasmineOperand rhs = generate(genCtx, builder, ast.child(1), elementType);
            builder_func(builder, resultType, lhs, lhs, rhs);
        } else {
            JasmineOperand lhs = generate(genCtx, builder, ast.child(0), typeOf(ast, 0));
            JasmineOperand rhs = generate(genCtx, builder, ast.child(1), elementType);
            JasmineOperand temp = genCtx.temp();
            jasmine_append_load(builder, resultType, temp, lhs);
            builder_func(builder, resultType, temp, temp, rhs);
            jasmine_append_store(builder, resultType, lhs, temp);
        }
        return JASMINE_INVALID_OPERAND;
    }

    JasmineOperand generateIncrDecr(GenerationContext& genCtx, JasmineBuilder builder, Type destType, AST ast) {
        auto binOp = ast.kind() == ASTKind::PreIncr || ast.kind() == ASTKind::PostIncr
            ? jasmine_append_add
            : jasmine_append_sub;
        bool isPre = ast.kind() == ASTKind::PreIncr || ast.kind() == ASTKind::PreDecr;

        if (ast.child(0).kind() == ASTKind::AddressOf && isNonStaticVar(ast.child(0).child(0))) {
            // Unlike compound assignments, we always leave this as a load.
            // This is because increments and decrements can be used in
            // expression positions, which means modifying a variable could
            // invalidate a previous read of that variable. Rather than add a
            // conservative move from every variable use, we turn pre/post
            // increment/decrement into memory operations.
        }
        Type ptrType = typeOf(ast, 0);
        Type elementType = expand(ptrType.asPtr().elementType());
        JasmineType varType = genCtx.lower(elementType);
        JasmineOperand base = generate(genCtx, builder, ast.child(0), ptrType);
        JasmineOperand temp = genCtx.temp();
        jasmine_append_load(builder, varType, temp, base);
        if (isPre) {
            binOp(builder, varType, temp, temp, genCtx.imm(1));
            jasmine_append_store(builder, varType, base, temp);
            return coerce(genCtx, builder, destType, elementType, temp);
        } else {
            JasmineOperand result = genCtx.temp();
            jasmine_append_mov(builder, varType, result, temp);
            binOp(builder, varType, temp, temp, genCtx.imm(1));
            jasmine_append_store(builder, varType, base, temp);
            return coerce(genCtx, builder, destType, elementType, result);
        }
    }

    ASTKind negateCondition(ASTKind kind) {
        switch (kind) {
            case ASTKind::Bool:
                return ASTKind::Bool;
            case ASTKind::Less:
                return ASTKind::GreaterEq;
            case ASTKind::LessEq:
                return ASTKind::Greater;
            case ASTKind::Equal:
                return ASTKind::NotEqual;
            case ASTKind::NotEqual:
                return ASTKind::Equal;
            case ASTKind::Greater:
                return ASTKind::LessEq;
            case ASTKind::GreaterEq:
                return ASTKind::Less;
            case ASTKind::And:
                return ASTKind::Or;
            case ASTKind::Or:
                return ASTKind::And;
            case ASTKind::Not:
                return ASTKind::Missing;
            case ASTKind::Is:
                return ASTKind::Is;
            default:
                return ASTKind::Local;
        }
    }

    void generatePattern(GenerationContext& genCtx, JasmineBuilder builder, AST pattern, Type inputType, JasmineOperand input, JasmineBlock fail);

    void generateConditionalBranch(GenerationContext& genCtx, JasmineBuilder builder, AST cond, JasmineBlock ifTrue, JasmineBlock ifFalse, bool negate) {
        JasmineOperand lhs, rhs;
        Type type;
        JasmineOperand condition;
        ASTKind knownCondOp = ASTKind::Missing;
        switch (cond.kind()) {
            case ASTKind::Less:
            case ASTKind::LessEq:
            case ASTKind::Greater:
            case ASTKind::GreaterEq:
                knownCondOp = cond.kind();
                type = typeOf(cond, 0);
                lhs = generate(genCtx, builder, cond.child(0), typeOf(cond, 0));
                rhs = generate(genCtx, builder, cond.child(1), typeOf(cond, 0));
                break;
            case ASTKind::Equal:
            case ASTKind::NotEqual:
                type = typeOf(cond, 0);
                if (isAtomOnly(type) && type.isUnion()) {
                    knownCondOp = cond.kind();
                    lhs = generate(genCtx, builder, cond.child(0), typeOf(cond, 0));
                    rhs = generate(genCtx, builder, cond.child(1), typeOf(cond, 0));
                    lhs = generateGetTag(genCtx, builder, type, AccessBase::local(lhs), genCtx.module->u32Type());
                    rhs = generateGetTag(genCtx, builder, type, AccessBase::local(rhs), genCtx.module->u32Type());
                    type = cond.module->u32Type();
                } else if (isAtom(type)) {
                    knownCondOp = ASTKind::Bool;
                    cond = cond.module->add(ASTKind::Bool, Constant::BoolConst(true));
                } else {
                    knownCondOp = cond.kind();
                    lhs = generate(genCtx, builder, cond.child(0), typeOf(cond, 0));
                    rhs = generate(genCtx, builder, cond.child(1), typeOf(cond, 0));
                }
                break;
            case ASTKind::And:
            case ASTKind::Or:
                knownCondOp = cond.kind();
                type = genCtx.module->boolType();
                break;
            case ASTKind::Not:
                knownCondOp = cond.kind();
                type = cond.module->boolType();
                break;
            case ASTKind::Bool:
                knownCondOp = cond.kind();
                type = cond.module->boolType();
                break;
            case ASTKind::Is:
                knownCondOp = cond.kind();
                type = cond.module->boolType();
                break;
            default:
                condition = generate(genCtx, builder, cond, genCtx.module->boolType());
                type = genCtx.module->boolType();
                break;
        }

        if (negate) {
            ASTKind condOpBefore = knownCondOp;
            knownCondOp = negateCondition(knownCondOp);
            if (knownCondOp == ASTKind::Missing) {
                // This happens when we negate a Not node - in order words, we
                // just want to generate a normal branch.
                return generateConditionalBranch(genCtx, builder, cond.child(0), ifTrue, ifFalse, false);
            }
            if (knownCondOp == ASTKind::Local || knownCondOp == ASTKind::Bool || knownCondOp == ASTKind::Is) {
                // We can't negate a boolean by swapping the condition, so we
                // instead need to actually just swap the target blocks.
                swap(ifTrue, ifFalse);
            }
        }

        auto currentBlock = jasmine_current_block(builder);

        switch (knownCondOp) {
            case ASTKind::Bool:
                jasmine_append_br(builder, (negate ? !cond.boolConst() : cond.boolConst()) ? genCtx.addEdge(currentBlock, ifTrue) : genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::Less:
                jasmine_append_br_lt(builder, genCtx.lower(type), lhs, rhs, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::LessEq:
                jasmine_append_br_le(builder, genCtx.lower(type), lhs, rhs, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::Equal:
                jasmine_append_br_eq(builder, genCtx.lower(type), lhs, rhs, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::NotEqual:
                jasmine_append_br_ne(builder, genCtx.lower(type), lhs, rhs, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::Greater:
                jasmine_append_br_gt(builder, genCtx.lower(type), lhs, rhs, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::GreaterEq:
                jasmine_append_br_ge(builder, genCtx.lower(type), lhs, rhs, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
            case ASTKind::Not:
                generateConditionalBranch(genCtx, builder, cond.child(0), ifTrue, ifFalse, true);
                break;
            case ASTKind::And: {
                JasmineBlock continuation = genCtx.addBlock();
                generateConditionalBranch(genCtx, builder, cond.child(0), ifFalse, continuation, !negate);
                jasmine_builder_set_block(builder, continuation);
                generateConditionalBranch(genCtx, builder, cond.child(1), ifFalse, ifTrue, !negate);
                break;
            }
            case ASTKind::Or: {
                JasmineBlock continuation = genCtx.addBlock();
                generateConditionalBranch(genCtx, builder, cond.child(0), ifTrue, continuation, negate);
                jasmine_builder_set_block(builder, continuation);
                generateConditionalBranch(genCtx, builder, cond.child(1), ifTrue, ifFalse, negate);
                break;
            }
            case ASTKind::Is: {
                Type inputType = typeOf(cond, 0);
                auto input = generate(genCtx, builder, cond.child(0), inputType);
                generatePattern(genCtx, builder, cond.child(1), inputType, input, ifFalse);
                jasmine_append_br(builder, genCtx.addEdgeTo(ifTrue));
                break;
            }
            default:
                jasmine_append_br_if(builder, genCtx.lower(type), condition, genCtx.addEdge(currentBlock, ifTrue), genCtx.addEdge(currentBlock, ifFalse));
                break;
        }
    }

    AccessBase materializeAccessBase(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AST ast) {
        if (isStaticVar(ast))
            return AccessBase::global(genCtx.global(ast.variable()));
        else if (ast.kind() == ASTKind::Capture)
            return AccessBase::capture(ast.variable() + (genCtx.func()->isCoroutine ? 2 : 0), genCtx.func()->captures[ast.variable()].byRef);
        return AccessBase::local(generate(genCtx, builder, ast, baseType));
    }

    triple<Type, JasmineOperand, bool> materializeAggregateBase(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase base) {
        bool isPointer = baseType.isPtr();
        Type aggregateType = isPointer ? expand(baseType.asPtr().elementType()) : expand(baseType);
        if (base.kind == AccessBase::Global) { // Base is a global, implicitly a pointer.
            if (isPointer) { // Global pointer needs double dereference.
                JasmineOperand ptr = genCtx.temp();
                jasmine_append_load(builder, JASMINE_TYPE_PTR, ptr, base.operand);
                base.operand = ptr;
            }
            isPointer = true;
        } else if (base.kind == AccessBase::Capture) {
            if (base.byRef && isPointer) {
                JasmineOperand ptr = genCtx.temp();
                jasmine_append_load_field(builder, genCtx.closureType(), ptr, genCtx.closure(), base.id);
                base.operand = ptr;
            } else if (base.byRef) {
                JasmineOperand ptr = genCtx.temp();
                jasmine_append_load_field(builder, genCtx.closureType(), ptr, genCtx.closure(), base.id);
                isPointer = true;
                base.operand = ptr;
            } else {
                JasmineOperand ptr = genCtx.temp();
                jasmine_append_offset_field(builder, genCtx.closureType(), ptr, genCtx.closure(), base.id);
                isPointer = true;
                base.operand = ptr;
            }
        }
        return { aggregateType, base.operand, isPointer };
    }

    triple<JasmineType, Type, u32> computeFieldAccessTypes(GenerationContext& genCtx, Type aggregateType, u32 fieldId) {
        if (aggregateType.isUnion()) {
            assert(fieldId == 0);
            aggregateType = aggregateType.asUnion().caseType(0);
        }
        if (aggregateType.isStruct()) {
            auto structType = aggregateType.asStruct();
            auto fieldType = expand(structType.fieldType(fieldId));
            if (structType.isCase())
                fieldId ++; // Account for tag field.
            return { genCtx.lower(aggregateType), fieldType, fieldId };
        } else if (aggregateType.isNamed()) {
            // Invalid in normal GetField, but fine here since we're just using
            // it as a codegen helper.
            auto namedType = aggregateType.asNamed();
            auto fieldType = expand(namedType.innerType());
            if (namedType.isCase())
                fieldId ++;
            return { genCtx.lower(aggregateType), fieldType, fieldId };
        } else if (aggregateType.isTuple()) {
            auto tupleType = aggregateType.asTuple();
            auto fieldType = expand(tupleType.fieldType(fieldId));
            return { genCtx.lower(aggregateType), fieldType, fieldId };
        } else
            unreachable("Invalid type ", aggregateType, " for field access base.");
    }

    JasmineOperand generateGetTag(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, Type destType) {
        const auto [aggregateType, baseRef, isPointerRef] = materializeAggregateBase(genCtx, builder, baseType, aggregate);
        const auto [loweredAggregate, fieldType, _] = computeFieldAccessTypes(genCtx, aggregateType, 0);

        auto base = baseRef;
        auto isPointer = isPointerRef;

        if (aggregateType.isUnion() && !isPointer) {
            auto tmp = genCtx.temp();
            jasmine_append_addr(builder, JASMINE_TYPE_PTR, tmp, base);
            base = tmp;
            isPointer = true;
        }

        JasmineOperand result = genCtx.temp();
        if (isPointer) {
            jasmine_append_load_field(builder, loweredAggregate, result, base, 0);
            return coerce(genCtx, builder, destType, genCtx.module->u32Type(), result);
        }
        jasmine_append_get_field(builder, loweredAggregate, result, base, 0);
        return coerce(genCtx, builder, destType, genCtx.module->u32Type(), result);
    }

    JasmineOperand generateGetField(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, u32 fieldId, Type destType) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);
        const auto [loweredAggregate, fieldType, id] = computeFieldAccessTypes(genCtx, aggregateType, fieldId);

        JasmineOperand result = genCtx.temp();
        if (isPointer) {
            jasmine_append_load_field(builder, loweredAggregate, result, base, id);
            return coerce(genCtx, builder, destType, fieldType, result);
        }
        jasmine_append_get_field(builder, loweredAggregate, result, base, id);
        return coerce(genCtx, builder, destType, fieldType, result);
    }

    JasmineOperand generateAddrField(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, u32 fieldId) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);
        const auto [loweredAggregate, fieldType, id] = computeFieldAccessTypes(genCtx, aggregateType, fieldId);

        JasmineOperand result = genCtx.temp();
        if (isPointer) {
            jasmine_append_offset_field(builder, loweredAggregate, result, base, id);
            return result;
        }
        jasmine_append_addr_field(builder, loweredAggregate, result, base, id);
        return result;
    }

    Type getFieldType(Type baseType, u32 fieldId) {
        bool isPointer = baseType.isPtr();
        Type aggregateType = isPointer ? expand(baseType.asPtr().elementType()) : baseType;
        if (aggregateType.isStruct())
            return expand(aggregateType.asStruct().fieldType(fieldId));
        else if (aggregateType.isNamed())
            return expand(aggregateType.asNamed().innerType());
        else if (aggregateType.isTuple())
            return expand(aggregateType.asTuple().fieldType(fieldId));
        else
            unreachable("Invalid type ", aggregateType, " for field access base.");
    }

    void generateSetField(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, u32 fieldId, JasmineOperand value) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);
        const auto [loweredAggregate, fieldType, id] = computeFieldAccessTypes(genCtx, aggregateType, fieldId);
        if (isPointer) {
            jasmine_append_store_field(builder, loweredAggregate, base, id, value);
            return;
        }
        jasmine_append_set_field(builder, loweredAggregate, base, id, value);
    }

    JasmineOperand generateLength(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, Type destType) {
        bool isPointer = baseType.isPtr();
        Type aggregateType = isPointer ? expand(baseType.asPtr().elementType()) : baseType;
        if (aggregateType.isArray())
            return genCtx.imm(aggregateType.asArray().length());
        JasmineOperand result = genCtx.temp();
        {
            const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);
            if (isPointer)
                jasmine_append_load_field(builder, genCtx.lower(aggregateType), result, base, 1);
            else
                jasmine_append_get_field(builder, genCtx.lower(aggregateType), result, base, 1);
        }
        return coerce(genCtx, builder, destType, genCtx.module->u64Type(), result);
    }

    JasmineOperand generateGetIndex(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, JasmineOperand index, Type destType) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);

        JasmineOperand result = genCtx.temp();
        if (aggregateType.isArray()) {
            auto elementType = expand(aggregateType.asArray().elementType());
            auto loweredElement = genCtx.lower(elementType);
            if (isPointer)
                jasmine_append_load_index(builder, loweredElement, result, base, JASMINE_TYPE_U64, index);
            else
                jasmine_append_get_index(builder, loweredElement, result, base, JASMINE_TYPE_U64, index);
            return coerce(genCtx, builder, destType, elementType, result);
        } else if (aggregateType.isSlice()) {
            auto elementType = expand(aggregateType.asSlice().elementType());
            auto loweredElement = genCtx.lower(elementType);
            JasmineOperand ptr = genCtx.temp();
            if (isPointer)
                jasmine_append_load_field(builder, genCtx.lower(aggregateType), ptr, base, 0);
            else
                jasmine_append_get_field(builder, genCtx.lower(aggregateType), ptr, base, 0);
            jasmine_append_load_index(builder, loweredElement, result, ptr, JASMINE_TYPE_U64, index);
            return coerce(genCtx, builder, destType, elementType, result);
        } else
            unreachable("Invalid base type ", baseType, " for indexed access.");
    }

    JasmineOperand generateAddrIndex(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, JasmineOperand index) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);

        JasmineOperand result = genCtx.temp();
        if (aggregateType.isArray()) {
            auto loweredElement = genCtx.lower(expand(aggregateType.asArray().elementType()));
            if (isPointer)
                jasmine_append_offset_index(builder, loweredElement, result, base, JASMINE_TYPE_U64, index);
            else
                jasmine_append_addr_index(builder, loweredElement, result, base, JASMINE_TYPE_U64, index);
            return result;
        } else if (aggregateType.isSlice()) {
            auto loweredElement = genCtx.lower(expand(aggregateType.asSlice().elementType()));
            JasmineOperand ptr = genCtx.temp();
            if (isPointer)
                jasmine_append_load_field(builder, genCtx.lower(aggregateType), ptr, base, 0);
            else
                jasmine_append_get_field(builder, genCtx.lower(aggregateType), ptr, base, 0);
            jasmine_append_offset_index(builder, loweredElement, result, ptr, JASMINE_TYPE_U64, index);
            return result;
        } else
            unreachable("Invalid base type ", baseType, " for indexed access.");
    }

    void generateSetIndex(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, JasmineOperand index, AST src) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);

        if (aggregateType.isArray()) {
            auto elementType = expand(aggregateType.asArray().elementType());
            auto loweredElement = genCtx.lower(elementType);
            JasmineOperand value = generate(genCtx, builder, src, elementType);
            if (isPointer)
                jasmine_append_store_index(builder, loweredElement, base, JASMINE_TYPE_U64, index, value);
            else
                jasmine_append_set_index(builder, loweredElement, base, JASMINE_TYPE_U64, index, value);
        } else if (aggregateType.isSlice()) {
            auto elementType = expand(aggregateType.asSlice().elementType());
            auto loweredElement = genCtx.lower(elementType);
            JasmineOperand value = generate(genCtx, builder, src, elementType);
            JasmineOperand ptr = genCtx.temp();
            if (isPointer)
                jasmine_append_load_field(builder, genCtx.lower(aggregateType), ptr, base, 0);
            else
                jasmine_append_get_field(builder, genCtx.lower(aggregateType), ptr, base, 0);
            jasmine_append_store_index(builder, loweredElement, ptr, JASMINE_TYPE_U64, index, value);
        } else
            unreachable("Invalid base type ", baseType, " for indexed access.");
    }

    JasmineOperand generateGetSlice(GenerationContext& genCtx, JasmineBuilder builder, Type baseType, AccessBase aggregate, maybe<JasmineOperand> low, maybe<JasmineOperand> high, Type* type) {
        const auto [aggregateType, base, isPointer] = materializeAggregateBase(genCtx, builder, baseType, aggregate);

        JasmineOperand addr, size;
        JasmineType loweredSlice;
        if (aggregateType.isArray()) {
            auto arrayType = aggregateType.asArray();
            auto elementType = expand(arrayType.elementType());
            auto loweredElement = genCtx.lower(elementType);
            if (type)
                *type = genCtx.module->sliceType(elementType);
            loweredSlice = genCtx.lower(genCtx.module->sliceType(elementType));

            if (!low && !high) {
                addr = genCtx.temp();
                if (isPointer)
                    jasmine_append_mov(builder, JASMINE_TYPE_PTR, addr, base);
                else
                    jasmine_append_addr(builder, JASMINE_TYPE_PTR, addr, base);
                size = jasmine_imm(jasmine_current_function(builder), arrayType.length());
            } else if (!low) {
                addr = genCtx.temp();
                if (isPointer)
                    jasmine_append_mov(builder, JASMINE_TYPE_PTR, addr, base);
                else
                    jasmine_append_addr(builder, JASMINE_TYPE_PTR, addr, base);
                size = *high;
            } else if (!high) {
                addr = genCtx.temp(), size = genCtx.temp();
                if (isPointer)
                    jasmine_append_offset_index(builder, loweredElement, addr, base, genCtx.sizeType(), *low);
                else
                    jasmine_append_addr_index(builder, loweredElement, addr, base, genCtx.sizeType(), *low);
                jasmine_append_sub(builder, genCtx.sizeType(), size, jasmine_imm(jasmine_current_function(builder), arrayType.length()), *low);
            } else {
                addr = genCtx.temp(), size = genCtx.temp();
                if (isPointer)
                    jasmine_append_offset_index(builder, loweredElement, addr, base, genCtx.sizeType(), *low);
                else
                    jasmine_append_addr_index(builder, loweredElement, addr, base, genCtx.sizeType(), *low);
                jasmine_append_sub(builder, genCtx.sizeType(), size, *high, *low);
            }
        } else if (aggregateType.isSlice()) {
            auto sliceType = aggregateType.asSlice();
            if (type)
                *type = sliceType;
            auto elementType = expand(sliceType.elementType());
            loweredSlice = genCtx.lower(sliceType);
            auto loweredElement = genCtx.lower(elementType);

            if (!low && !high) {
                addr = genCtx.temp(), size = genCtx.temp();
                if (isPointer) {
                    jasmine_append_load_field(builder, loweredSlice, addr, base, 0);
                    jasmine_append_load_field(builder, loweredSlice, size, base, 1);
                } else {
                    jasmine_append_get_field(builder, loweredSlice, addr, base, 0);
                    jasmine_append_get_field(builder, loweredSlice, size, base, 1);
                }
            } else if (!low) {
                addr = genCtx.temp();
                if (isPointer)
                    jasmine_append_load_field(builder, loweredSlice, addr, base, 0);
                else
                    jasmine_append_get_field(builder, loweredSlice, addr, base, 0);
                size = *high;
            } else if (!high) {
                addr = genCtx.temp(), size = genCtx.temp();
                if (isPointer) {
                    jasmine_append_load_field(builder, loweredSlice, addr, base, 0);
                    jasmine_append_load_field(builder, loweredSlice, size, base, 1);
                } else {
                    jasmine_append_get_field(builder, loweredSlice, addr, base, 0);
                    jasmine_append_get_field(builder, loweredSlice, size, base, 1);
                }
                jasmine_append_offset_index(builder, loweredElement, addr, addr, genCtx.sizeType(), *low);
                jasmine_append_sub(builder, genCtx.sizeType(), size, size, *low);
            } else {
                addr = genCtx.temp(), size = genCtx.temp();
                if (isPointer)
                    jasmine_append_load_field(builder, loweredSlice, addr, base, 0);
                else
                    jasmine_append_get_field(builder, loweredSlice, addr, base, 0);
                jasmine_append_offset_index(builder, loweredElement, addr, addr, genCtx.sizeType(), *low);
                jasmine_append_sub(builder, genCtx.sizeType(), size, *high, *low);
            }
        }

        auto result = genCtx.temp();
        jasmine_append_set_field(builder, loweredSlice, result, 0, addr);
        jasmine_append_set_field(builder, loweredSlice, result, 1, size);

        // TODO: This might need coercing, but it's unclear since GetSlice
        // should always return a slice.
        return result;
    }

    void generatePattern(GenerationContext& genCtx, JasmineBuilder builder, AST pattern, Type inputType, JasmineOperand input, JasmineBlock fail) {
        // Either this function branches to the provided failure block, or it
        // leaves control at the current tip of instruction generation where we
        // expect to enter the case body.

        if (pattern.missing())
            return;

        if UNLIKELY(config::jasmineASTComments) {
            i8 buffer[1024];
            slice<i8> output = { buffer, 1024 };
            for (u32 i = 0; i < genCtx.expressionDepth; i ++)
                output = format(output, ' ');
            output = format(output, "(pattern ", ASTWithDepth { pattern, 2 }, ")");
            jasmine_append_comment(builder, buffer, 1024 - output.size());
        }
        ExpressionDepthScope expressionDepth(genCtx, config::jasmineASTComments);

        auto getLValue = [&](AST pattern) -> JasmineOperand {
            assert(pattern.kind() == ASTKind::VarDecl);
            auto varType = genCtx.lower(typeOf(pattern));
            if (isNonStaticVar(pattern.child(1))) {
                auto result = genCtx.temp();
                jasmine_append_addr(builder, varType, result, genCtx.local(pattern.child(1).variable()));
                return result;
            } else {
                assert(pattern.child(1).kind() == ASTKind::Global);
                auto varInfo = pattern.child(1).varInfo();
                auto name = pattern.module->str(varInfo.name);
                jasmine_define_static_uninit(genCtx.output, varType, name.data(), name.size());
                return genCtx.staticref(name);
            }
        };

        JasmineBlock continuation;
        switch (pattern.kind()) {
            case ASTKind::Bool: {
                continuation = genCtx.addBlock();
                jasmine_append_br_if(builder, genCtx.lower(inputType), input, genCtx.addEdgeTo(continuation), genCtx.addEdgeTo(fail));
                jasmine_builder_set_block(builder, continuation);
                break;
            }

            case ASTKind::Float: {
                continuation = genCtx.addBlock();
                auto imm = expand(inputType) == F32 ? genCtx.f32imm(pattern.floatConst()) : genCtx.f64imm(pattern.floatConst());
                jasmine_append_br_eq(builder, genCtx.lower(inputType), input, imm, genCtx.addEdgeTo(continuation), genCtx.addEdgeTo(fail));
                jasmine_builder_set_block(builder, continuation);
                break;
            }

            case ASTKind::Int:
                continuation = genCtx.addBlock();
                jasmine_append_br_eq(builder, genCtx.lower(inputType), input, genCtx.imm(pattern.intConst()), genCtx.addEdgeTo(continuation), genCtx.addEdgeTo(fail));
                jasmine_builder_set_block(builder, continuation);
                break;

            case ASTKind::Unsigned:
                continuation = genCtx.addBlock();
                jasmine_append_br_eq(builder, genCtx.lower(inputType), input, genCtx.imm(pattern.uintConst()), genCtx.addEdgeTo(continuation), genCtx.addEdgeTo(fail));
                jasmine_builder_set_block(builder, continuation);
                break;

            case ASTKind::Char:
                continuation = genCtx.addBlock();
                jasmine_append_br_eq(builder, genCtx.lower(inputType), input, genCtx.imm(pattern.charConst()), genCtx.addEdgeTo(continuation), genCtx.addEdgeTo(fail));
                jasmine_builder_set_block(builder, continuation);
                break;

            case ASTKind::VarDecl: {
                auto baseType = expand(inputType);
                if (baseType.isPtr())
                    baseType = expand(baseType.asPtr().elementType());
                auto patternType = typeOf(pattern);
                Type caseType = patternType.isPtr() ? expand(patternType.asPtr().elementType()) : patternType;
                JasmineType loweredPattern = genCtx.lower(patternType);
                if (baseType.isUnion() && !caseType.isUnion()) {
                    // Really we want to dispatch to one of our cases. We
                    // implement this by recursively calling
                    // generatePattern again once we've isolated the right
                    // subtype.

                    genCtx.ensureTypeTag(caseType);
                    u32 id;
                    if (caseType.isStruct())
                        id = caseType.asStruct().typeTag();
                    else if (caseType.isNamed())
                        id = caseType.asNamed().typeTag();
                    else
                        unreachable("Unions can only match against specific struct or named type members.");

                    auto tag = genCtx.temp();
                    JasmineType loweredCase = genCtx.lower(caseType);
                    if (expand(inputType).isPtr())
                        jasmine_append_load_field(builder, loweredCase, tag, input, 0); // Tag is always the first field.
                    else
                        jasmine_append_get_field(builder, loweredCase, tag, input, 0);
                    continuation = genCtx.addBlock();
                    jasmine_append_br_ne(builder, genCtx.tagType(), tag, genCtx.imm(id), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                    jasmine_builder_set_block(builder, continuation);
                }

                auto varType = loweredPattern;
                if (baseType.isPtr() && !patternType.isPtr()) {
                    JasmineOperand value = genCtx.temp();
                    jasmine_append_load(builder, varType, value, input);
                    input = value;
                }

                auto coercedInput = coerce(genCtx, builder, patternType, inputType, input);
                if (pattern.child(1).kind() == ASTKind::Capture) {
                    assert(genCtx.func()->isCoroutine);
                    jasmine_append_store_field(builder, genCtx.closureType(), genCtx.closure(), pattern.child(1).variable() + 2, coercedInput);
                } else if (isNonStaticVar(pattern.child(1)))
                    jasmine_append_mov(builder, varType, genCtx.local(pattern.child(1).variable()), coercedInput);
                else {
                    assert(pattern.child(1).kind() == ASTKind::Global);
                    auto varInfo = pattern.child(1).varInfo();
                    auto name = pattern.module->str(varInfo.name);
                    jasmine_define_static_uninit(genCtx.output, varType, name.data(), name.size());
                    jasmine_append_store(builder, varType, genCtx.global(pattern.child(1).variable()), coercedInput);
                }
                break;
            }

            case ASTKind::Splat:
                unreachable("Should have handled splat in advance from parent pattern to avoid unnecessary copying.");

            case ASTKind::Construct: {
                // We know the input matches this pattern from earlier. But
                // how we handle it depends on exactly what the input type is.
                auto baseType = expand(inputType);
                if (baseType.isPtr())
                    baseType = expand(baseType.asPtr().elementType());
                switch (baseType.kind()) {
                    case TypeKind::Union: {
                        // Really we want to dispatch to one of our cases. We
                        // implement this by recursively calling
                        // generatePattern again once we've isolated the right
                        // subtype.

                        Type patternType = expand(typeOf(pattern));
                        JasmineType loweredPattern = genCtx.lower(patternType);

                        genCtx.ensureTypeTag(patternType);
                        u32 id;
                        if (patternType.isStruct())
                            id = patternType.asStruct().typeTag();
                        else if (patternType.isNamed())
                            id = patternType.asNamed().typeTag();
                        else
                            unreachable("Unions can only match against specific struct or named type members.");

                        JasmineOperand ptr = input;
                        if (!expand(inputType).isPtr()) {
                            ptr = genCtx.temp();
                            jasmine_append_addr(builder, loweredPattern, ptr, input);
                        }
                        auto tag = genCtx.temp();
                        jasmine_append_load_field(builder, loweredPattern, tag, ptr, 0); // Tag is always the first field.
                        continuation = genCtx.addBlock();
                        jasmine_append_br_ne(builder, genCtx.tagType(), tag, genCtx.imm(id), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                        jasmine_builder_set_block(builder, continuation);
                        generatePattern(genCtx, builder, pattern, genCtx.module->ptrType(patternType), ptr, fail);
                        break;
                    }

                    case TypeKind::Struct: {
                        // Either we statically match, or we don't do anything.
                        if (typeOf(pattern) != baseType) {
                            continuation = genCtx.addBlock();
                            jasmine_append_br(builder, genCtx.addEdgeTo(fail));
                            genCtx.isUnreachable = true;
                            break;
                        }

                        auto structType = baseType.asStruct();
                        for (u32 i = 0; i < structType.count(); i ++) {
                            if (pattern.child(i).kind() == ASTKind::Splat) {
                                auto splatType = typeOf(pattern.child(i + 1));
                                if (splatType == Void)
                                    break;
                                auto loweredStruct = genCtx.lower(structType);
                                auto loweredSplat = genCtx.lower(splatType);
                                JasmineOperand tuple = getLValue(pattern.child(i + 1).child(0));
                                for (u32 j = i; j < structType.count(); j ++) {
                                    auto field = generateGetField(genCtx, builder, inputType, AccessBase::local(input), j, expand(structType.fieldType(j)));
                                    jasmine_append_store_field(builder, loweredSplat, tuple, j - i, field);
                                }
                                break;
                            }
                            auto field = generateGetField(genCtx, builder, inputType, AccessBase::local(input), i, expand(structType.fieldType(i)));
                            generatePattern(genCtx, builder, pattern.child(i + 1), expand(structType.fieldType(i)), field, fail);
                        }
                        break;
                    }

                    case TypeKind::Named: {
                        // Either we statically match, or we don't do anything.
                        if (typeOf(pattern) != baseType) {
                            jasmine_append_br(builder, genCtx.addEdgeTo(fail));
                            genCtx.isUnreachable = true;
                            break;
                        }

                        auto namedType = baseType.asNamed();
                        auto field = generateGetField(genCtx, builder, inputType, AccessBase::local(input), 0, namedType.innerType());
                        generatePattern(genCtx, builder, pattern.child(1), namedType.innerType(), field, fail);
                        break;
                    }

                    default:
                        unreachable("Invalid type ", baseType, " for constructor pattern.");
                }

                break;
            }

            case ASTKind::List: {
                auto sliceType = genCtx.lower(typeOf(pattern));
                auto minLength = pattern.arity();
                i64 maxLength = pattern.arity();
                for (u32 i = 0; i < pattern.arity(); i ++) if (pattern.child(i).kind() == ASTKind::Splat)
                    minLength --, maxLength = -1;
                auto baseType = inputType;
                if (baseType.isPtr())
                    baseType = expand(baseType.asPtr().elementType());
                Type elementType;
                JasmineOperand length;
                if (baseType.isArray()) {
                    auto arrayType = baseType.asArray();
                    elementType = expand(arrayType.elementType());
                    if (arrayType.length() < minLength || (arrayType.length() > maxLength && maxLength != -1)) {
                        jasmine_append_br(builder, genCtx.addEdgeTo(fail));
                        return;
                    }
                    length = genCtx.imm(arrayType.length());
                } else {
                    assert(baseType.isSlice());
                    elementType = expand(baseType.asSlice().elementType());

                    length = generateLength(genCtx, builder, inputType, AccessBase::local(input), genCtx.module->u64Type());
                    if (minLength > 0 && maxLength == -1) {
                        continuation = genCtx.addBlock();
                        jasmine_append_br_lt(builder, genCtx.sizeType(), length, genCtx.imm(minLength), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                        jasmine_builder_set_block(builder, continuation);
                    } else if (minLength > 0) {
                        auto adj = genCtx.temp();
                        jasmine_append_sub(builder, genCtx.sizeType(), adj, length, genCtx.imm(minLength));
                        continuation = genCtx.addBlock();
                        jasmine_append_br_gt(builder, genCtx.sizeType(), adj, genCtx.imm(maxLength - minLength), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                        jasmine_builder_set_block(builder, continuation);
                    } else if (maxLength != -1) {
                        continuation = genCtx.addBlock();
                        jasmine_append_br_gt(builder, genCtx.sizeType(), length, genCtx.imm(maxLength), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                        jasmine_builder_set_block(builder, continuation);
                    }
                    // Otherwise, we have a minLength of 0, and no maxLength, so we evidently accept any input size.
                }

                bool hasDynamicIndex = false;
                JasmineOperand index;
                for (u32 i = 0; i < pattern.arity(); i ++) {
                    if (pattern.child(i).kind() == ASTKind::Splat) {
                        auto splat = pattern.child(i);
                        if (i == pattern.arity() - 1) {
                            auto value = generateGetSlice(genCtx, builder, inputType, AccessBase::local(input), some<JasmineOperand>(hasDynamicIndex ? index : genCtx.imm(i)), none<JasmineOperand>());
                            generatePattern(genCtx, builder, splat.child(0), typeOf(splat, 0), value, fail);
                            break;
                        } else {
                            assert(i < pattern.arity() - 1);
                            AST nextPattern = pattern.child(i + 1);
                            if (!hasDynamicIndex) {
                                hasDynamicIndex = true;
                                index = genCtx.temp();
                                jasmine_append_mov(builder, genCtx.sizeType(), index, genCtx.imm(i));
                            }
                            i ++;
                            auto start = genCtx.temp(), end = genCtx.temp();
                            jasmine_append_mov(builder, genCtx.sizeType(), start, index);

                            JasmineBlock continuation = genCtx.addBlock(), loopEnd = genCtx.addBlock(), loop = genCtx.addBlock();
                            jasmine_append_br_ge(builder, genCtx.sizeType(), index, length, genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                            jasmine_builder_set_block(builder, continuation);

                            auto field = generateGetIndex(genCtx, builder, inputType, AccessBase::local(input), index, elementType);
                            generatePattern(genCtx, builder, nextPattern, elementType, field, loop);
                            jasmine_append_br(builder, genCtx.addEdgeTo(loopEnd));
                            jasmine_builder_set_block(builder, loop);

                            jasmine_append_add(builder, genCtx.sizeType(), index, index, genCtx.imm(1));
                            continuation = genCtx.addBlock();
                            jasmine_append_br_ge(builder, genCtx.sizeType(), index, length, genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                            jasmine_builder_set_block(builder, continuation);
                            field = generateGetIndex(genCtx, builder, inputType, AccessBase::local(input), index, elementType);
                            generatePattern(genCtx, builder, nextPattern, elementType, field, loop);
                            jasmine_append_br(builder, genCtx.addEdgeTo(loopEnd));

                            jasmine_builder_set_block(builder, loopEnd);
                            jasmine_append_mov(builder, genCtx.sizeType(), end, index);
                            jasmine_append_add(builder, genCtx.sizeType(), index, index, genCtx.imm(1)); // Need one more advance since we also matched the next pattern.
                            auto value = generateGetSlice(genCtx, builder, inputType, AccessBase::local(input), some<JasmineOperand>(start), some<JasmineOperand>(end));
                            generatePattern(genCtx, builder, splat.child(0), typeOf(splat, 0), value, fail);
                            continue;
                        }
                    }
                    auto field = generateGetIndex(genCtx, builder, inputType, AccessBase::local(input), hasDynamicIndex ? index : genCtx.imm(i), elementType);
                    if (hasDynamicIndex)
                        jasmine_append_add(builder, genCtx.sizeType(), index, index, genCtx.imm(1));
                    auto subpattern = pattern.child(i);
                    generatePattern(genCtx, builder, subpattern, elementType, field, fail);
                }

                break;
            }

            case ASTKind::Tuple: {
                auto baseType = inputType;
                if (baseType.isPtr())
                    baseType = expand(baseType.asPtr().elementType());
                auto tupleType = baseType.asTuple();
                for (u32 i = 0; i < tupleType.count(); i ++) {
                    if (pattern.child(i).kind() == ASTKind::Splat) {
                        auto loweredTuple = genCtx.lower(tupleType);
                        JasmineOperand tuple = getLValue(pattern.child(i).child(0));
                        for (u32 j = i; j < tupleType.count(); j ++) {
                            auto temp = genCtx.temp();
                            auto field = generateGetField(genCtx, builder, inputType, AccessBase::local(input), j, tupleType.fieldType(j));
                            jasmine_append_store_field(builder, loweredTuple, tuple, j - i, field);
                        }
                        break;
                    }
                    auto field = generateGetField(genCtx, builder, inputType, AccessBase::local(input), i, tupleType.fieldType(i));
                    generatePattern(genCtx, builder, pattern.child(i), tupleType.fieldType(i), field, fail);
                }

                break;
            }

            case ASTKind::TypeField:
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::FunType:
            case ASTKind::TupleType:
            case ASTKind::PtrType:
            case ASTKind::SliceType:
            case ASTKind::OwnType:
            case ASTKind::UninitType:
            case ASTKind::ArrayType:
            case ASTKind::GenericInst: {
                Type patternType = expand(evaluateType(genCtx.module, genCtx.func(), pattern));

                bool allCases = true;
                if (patternType.isTuple()) {
                    bool allCases = true;
                    auto tup = patternType.asTuple();
                    for (u32 i = 0; i < tup.count(); i ++) if (!isCase(expand(tup.fieldType(i)))) {
                        allCases = false;
                        break;
                    }
                } else if (!isCase(patternType))
                    allCases = false;

                if (!allCases)
                    return; // Simple type matching always passes, as long as typechecking didn't fail.

                auto baseType = expand(inputType);
                if (baseType.isPtr())
                    baseType = expand(baseType.asPtr().elementType());
                if (baseType.isTuple()) {
                    bool nontrivial = false;
                    for (u32 i = 0; i < baseType.asTuple().count(); i ++) {
                        Type fieldType = expand(baseType.asTuple().fieldType(i));
                        if (fieldType.isPtr())
                            fieldType = expand(fieldType.asPtr().elementType());
                        if (fieldType.isUnion()) {
                            nontrivial = true;
                            break;
                        }
                    }
                    if (!nontrivial)
                        return;
                } else if (!baseType.isUnion())
                    return; // If the base isn't a union, typechecking is similarly tautological.

                JasmineType loweredPattern = genCtx.lower(patternType);

                if (patternType.isTuple()) {
                    auto tup = patternType.asTuple();
                    auto inputTuple = baseType.asTuple();
                    for (u32 i = 0; i < tup.count(); i ++) {
                        auto tag = genCtx.temp();
                        auto fieldType = expand(inputTuple.fieldType(i));

                        auto baseFieldType = fieldType;
                        if (baseFieldType.isPtr())
                            baseFieldType = expand(baseFieldType.asPtr().elementType());

                        if (!baseFieldType.isUnion())
                            continue; // Trivial type match.

                        auto field = fieldType.isPtr()
                            ? generateGetField(genCtx, builder, baseType, AccessBase::local(input), i, fieldType)
                            : generateAddrField(genCtx, builder, baseType, AccessBase::local(input), i);
                        jasmine_append_load_field(builder, genCtx.lower(tup.fieldType(i)), tag, field, 0);

                        continuation = genCtx.addBlock();
                        Type patternFieldType = expand(tup.fieldType(i));
                        u32 id;
                        if (patternFieldType.isStruct())
                            id = patternFieldType.asStruct().typeTag();
                        else if (patternFieldType.isNamed())
                            id = patternFieldType.asNamed().typeTag();
                        else
                            unreachable("Unions can only match against specific struct or named type members.");
                        jasmine_append_br_ne(builder, genCtx.tagType(), tag, genCtx.imm(id), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                        jasmine_builder_set_block(builder, continuation);
                    }
                } else {
                    u32 id;
                    if (patternType.isStruct())
                        id = patternType.asStruct().typeTag();
                    else if (patternType.isNamed())
                        id = patternType.asNamed().typeTag();
                    else
                        unreachable("Unions can only match against specific struct or named type members.");

                    JasmineOperand ptr = input;
                    if (!expand(inputType).isPtr()) {
                        ptr = genCtx.temp();
                        jasmine_append_addr(builder, loweredPattern, ptr, input);
                    }
                    auto tag = genCtx.temp();
                    jasmine_append_load_field(builder, loweredPattern, tag, ptr, 0); // Tag is always the first field.
                    continuation = genCtx.addBlock();
                    jasmine_append_br_ne(builder, genCtx.tagType(), tag, genCtx.imm(id), genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));
                    jasmine_builder_set_block(builder, continuation);
                }
                break;
            }

            default:
                unreachable("TODO: Implement codegen for pattern ", pattern);
        }
    }

    void generateMatch(GenerationContext& genCtx, JasmineBuilder builder, AST match) {
        Type inputType = typeOf(match.function(), match.child(0));
        JasmineOperand input = generate(genCtx, builder, match.child(0), inputType);
        JasmineType loweredInput = genCtx.lower(inputType);

        JasmineBlock continuation = genCtx.addBlock();
        bool anyNonUnreachable = false;
        for (u32 i = 1; i < match.arity(); i ++) {
            AST matchCase = match.child(i);
            JasmineBlock fail = i == match.arity() - 1 ? continuation : genCtx.addBlock();

            generatePattern(genCtx, builder, matchCase.child(0), inputType, input, fail);
            generate(genCtx, builder, matchCase.child(1), genCtx.module->voidType());
            if (!genCtx.isUnreachable) {
                anyNonUnreachable = true;
                jasmine_append_br(builder, genCtx.addEdgeTo(continuation));
            }

            genCtx.isUnreachable = false;
            jasmine_builder_set_block(builder, fail);
        }
        if (!anyNonUnreachable)
            jasmine_append_trap(builder);
    }

    bool needsConstructor(Module* module, Type type);
    bool needsDestructor(Module* module, Type type);

    pair<bool, bool> populateNeedsConstructorDestructor(Module* module, Type type) {
        bool ctor = false, dtor = false;

        type = expand(type);
        switch (type.kind()) {
            case TypeKind::Primitive:
            case TypeKind::Numeric:
            case TypeKind::Function:
                break;
            case TypeKind::Pointer:
                ctor = dtor = type.asPtr().isOwn();
                break;
            case TypeKind::Slice:
                ctor = dtor = type.asSlice().isOwn();
                break;
            case TypeKind::Array:
                ctor = needsConstructor(module, type.asArray().elementType());
                dtor = needsDestructor(module, type.asArray().elementType());
                break;
            case TypeKind::Named:
                ctor = needsConstructor(module, type.asNamed().innerType());
                dtor = needsDestructor(module, type.asNamed().innerType());
                break;
            case TypeKind::Tuple: {
                for (u32 i = 0; i < type.asTuple().count(); i ++) {
                    if (needsConstructor(module, type.asTuple().fieldType(i)))
                        ctor = true;
                    if (needsDestructor(module, type.asTuple().fieldType(i)))
                        dtor = true;
                    if (ctor && dtor)
                        break;
                }
                break;
            }
            case TypeKind::Struct: {
                for (u32 i = 0; i < type.asStruct().count(); i ++) {
                    if (needsConstructor(module, type.asStruct().fieldType(i)))
                        ctor = true;
                    if (needsDestructor(module, type.asStruct().fieldType(i)))
                        dtor = true;
                    if (ctor && dtor)
                        break;
                }
                break;
            }
            case TypeKind::Union: {
                for (u32 i = 0; i < type.asUnion().count(); i ++) {
                    if (needsConstructor(module, type.asUnion().caseType(i)))
                        ctor = true;
                    if (needsDestructor(module, type.asUnion().caseType(i)))
                        dtor = true;
                    if (ctor && dtor)
                        break;
                }
                break;
            }
            case TypeKind::Range:
            case TypeKind::Var:
                unreachable("Shouldn't see these types after expanding.");
        }

        module->constructorDestructorInited.on(type.index);
        if (ctor)
            module->needsConstructor.on(type.index);
        if (dtor)
            module->needsDestructor.on(type.index);

        return { ctor, dtor };
    }

    bool needsConstructor(Module* module, Type type) {
        type = expand(type);
        if (module->constructorDestructorInited[type.index])
            return module->needsConstructor[type.index];

        return populateNeedsConstructorDestructor(module, type).first;
    }

    bool needsDestructor(Module* module, Type type) {
        type = expand(type);
        if (module->constructorDestructorInited[type.index])
            return module->needsDestructor[type.index];

        return populateNeedsConstructorDestructor(module, type).second;
    }

    u32 maxTag(Type type) {
        if (type.isNamed())
            return type.asNamed().typeTag();
        if (type.isStruct())
            return type.asStruct().typeTag();
        assert(type.isUnion());
        #ifndef RELEASE
            u32 max = 0;
            for (u32 i = 0; i < type.asUnion().count(); i ++)
                max = ::max(max, maxTag(type.asUnion().caseType(i)));
        #endif

        // We assume the rightmost case gets the last tag. Otherwise we'd have
        // to search the whole union tree which would suck. But we assert that
        // this is truly the minimum on debug builds.
        while (type.isUnion())
            type = type.asUnion().caseType(type.asUnion().count() - 1);
        u32 tag = maxTag(type);

        assert(max == tag);
        return tag;
    }

    u32 invalidTagFor(Type type) {
        return maxTag(type) + 1;
    }

    u32 bitsNeededForTag(Module* module, Type type) {
        u32 max = needsConstructor(module, type) ? invalidTagFor(type) : maxTag(type);
        return intLog2(max + 1);
    }

    struct RecursionChecker {
        vec<Type> trace;
        bitset<128> recursive;

        inline bool contains(Type type) {
            for (u32 i = 0; i < trace.size(); i ++)
                if (trace[i].index == type.index)
                    return true;
            return false;
        }

        inline void markRecursive(Type type) {
            for (u32 i = 0; i < trace.size(); i ++)
                if (trace[i].index == type.index)
                    recursive.on(i);
        }

        inline bool isRecursiveRoot() {
            return recursive[trace.size() - 1];
        }

        inline void push(Type type) {
            trace.push(type);
        }

        inline void pop() {
            trace.pop();
        }
    };

    struct RecursionCheckerScope {
        RecursionChecker& checker;

        RecursionCheckerScope(RecursionChecker& checker_in, Type type):
            checker(checker_in) {
            if (type)
                checker.push(type);
        }

        ~RecursionCheckerScope() {
            checker.pop();
        }
    };

    u32 constructorComplexity(RecursionChecker& trace, Module* module, Type type) {
        if (!needsConstructor(module, type))
            return 0;

        type = expand(type);
        if (trace.contains(type)) {
            if (isNominal(type.kind()))
                trace.markRecursive(type); // Try to avoid inlining any recursive named types.
            return 1;
        }

        RecursionCheckerScope scope(trace, type);

        switch (type.kind()) {
            case TypeKind::Primitive:
            case TypeKind::Numeric:
            case TypeKind::Function:
                unreachable("Shouldn't have reached here - none of these types should ever need a constructor.");
            case TypeKind::Pointer:
                return type.asPtr().isOwn() ? 1 : 0;
            case TypeKind::Slice:
                return type.asSlice().isOwn() ? 1 : 0;
            case TypeKind::Array:
                return constructorComplexity(trace, module, type.asArray().elementType());
            case TypeKind::Named: {
                auto complexity = constructorComplexity(trace, module, type.asNamed().innerType());
                if (trace.isRecursiveRoot())
                    return 1;
                return complexity;
            }
            case TypeKind::Tuple: {
                u32 total = 0;
                for (u32 i = 0; i < type.asTuple().count(); i ++)
                    total += constructorComplexity(trace, module, type.asTuple().fieldType(i));
                return total;
            }
            case TypeKind::Struct: {
                u32 total = 0;
                for (u32 i = 0; i < type.asStruct().count(); i ++)
                    total += constructorComplexity(trace, module, type.asStruct().fieldType(i));
                if (trace.isRecursiveRoot())
                    return 1;
                return total;
            }
            case TypeKind::Union: {
                // The only step we need here is setting an invalid tag, to
                // know if this instance was initialized or not.
                for (u32 i = 0; i < type.asUnion().count(); i ++)
                    if (needsConstructor(module, type.asUnion().caseType(i)))
                        return 1;
                return 0;
            }
            case TypeKind::Range:
            case TypeKind::Var:
                unreachable("Shouldn't see these types after expanding.");
        }
    }

    u32 destructorComplexity(RecursionChecker& trace, Module* module, Type type) {
        if (!needsDestructor(module, type))
            return 0;

        type = expand(type);
        if (trace.contains(type)) {
            if (isNominal(type.kind()))
                trace.markRecursive(type);
            return 1;
        }

        RecursionCheckerScope scope(trace, type);

        switch (type.kind()) {
            case TypeKind::Primitive:
            case TypeKind::Numeric:
            case TypeKind::Function:
                unreachable("Shouldn't have reached here - none of these types should ever need a destructor.");
            case TypeKind::Pointer:
                return type.asPtr().isOwn() ? 1 + destructorComplexity(trace, module, type.asPtr().elementType()) : 0;
            case TypeKind::Slice:
                return type.asSlice().isOwn() ? 1 + destructorComplexity(trace, module, type.asSlice().elementType()) : 0;
            case TypeKind::Array:
                return destructorComplexity(trace, module, type.asArray().elementType());
            case TypeKind::Named: {
                auto complexity = destructorComplexity(trace, module, type.asNamed().innerType());
                if (trace.isRecursiveRoot())
                    return 1;
                return complexity;
            }
            case TypeKind::Tuple: {
                u32 total = 0;
                for (u32 i = 0; i < type.asTuple().count(); i ++)
                    total += destructorComplexity(trace, module, type.asTuple().fieldType(i));
                return total;
            }
            case TypeKind::Struct: {
                u32 total = 0;
                for (u32 i = 0; i < type.asStruct().count(); i ++)
                    total += destructorComplexity(trace, module, type.asStruct().fieldType(i));
                if (trace.isRecursiveRoot())
                    return 1;
                return total;
            }
            case TypeKind::Union: {
                u32 max = 0;
                for (u32 i = 0; i < type.asUnion().count(); i ++)
                    max = ::max(max, destructorComplexity(trace, module, type.asUnion().caseType(i)));
                return max;
            }
            case TypeKind::Range:
            case TypeKind::Var:
                unreachable("Shouldn't see these types after expanding.");
        }
    }

    bool shouldGenerateInline(Module* module, Type type, bool isConstructor, bool inDedicatedFunction) {
        if (inDedicatedFunction)
            return true; // We can revisit this later if destructors for nested fields get way too big.

        constexpr u32 InlineLimit = 8;

        type = expand(type);
        switch (type.kind()) {
            case TypeKind::Primitive:
            case TypeKind::Numeric:
            case TypeKind::Function:
                return true;
            case TypeKind::Pointer:
                return true;
            case TypeKind::Slice:
                return true;
            case TypeKind::Array:
                return shouldGenerateInline(module, type.asArray().elementType(), isConstructor, inDedicatedFunction);
            case TypeKind::Named: {
                RecursionChecker checker;
                RecursionCheckerScope scope(checker, type);
                return shouldGenerateInline(module, type.asNamed().innerType(), isConstructor, inDedicatedFunction) && !checker.isRecursiveRoot();
            }
            case TypeKind::Tuple:
            case TypeKind::Struct: {
                RecursionChecker checker;
                RecursionCheckerScope scope(checker, type);
                return (isConstructor ? constructorComplexity(checker, module, type) : destructorComplexity(checker, module, type)) <= InlineLimit && !checker.isRecursiveRoot();
            }
            case TypeKind::Union: {
                if (isConstructor)
                    return true;
                RecursionChecker checker;
                RecursionCheckerScope scope(checker, type);
                u32 max = 0;
                for (u32 i = 0; i < type.asUnion().count(); i ++) {
                    max = ::max(destructorComplexity(checker, module, type.asUnion().caseType(i)), max);
                    if (max > InlineLimit)
                        return false;
                }
                return !checker.isRecursiveRoot();
            }

            case TypeKind::Var:
            case TypeKind::Range:
                unreachable("Shouldn't see these type kinds at this phase.");
        }
    }

    JasmineType getNonUnionCase(GenerationContext& genCtx, Type type) {
        while (type.isUnion())
            type = type.asUnion().caseType(0);
        return genCtx.lower(type);
    }

    void generateConstructor(GenerationContext& genCtx, JasmineBuilder builder, Type type, JasmineOperand dst) {
        auto module = genCtx.module;
        if (!needsConstructor(module, type))
            return;

        auto func = jasmine_current_function(builder);
        type = expand(type);
        switch (type.kind()) {
            case TypeKind::Primitive:
            case TypeKind::Numeric:
            case TypeKind::Function:
                unreachable("Shouldn't have reached here - none of these types should ever need a destructor.");

            case TypeKind::Pointer:
                // Uninit own pointers must be initialized to null.
                if (type.asPtr().isOwn())
                    jasmine_append_store(builder, genCtx.lower(type), dst, jasmine_imm(func, 0));
                break;

            case TypeKind::Slice:
                // Ditto for the data fields in uninit own slices.
                if (type.asSlice().isOwn())
                    jasmine_append_store_field(builder, genCtx.lower(type), dst, 0, jasmine_imm(func, 0));
                break;

            case TypeKind::Array: {
                JasmineOperand length = jasmine_imm(jasmine_current_function(builder), type.asArray().length());
                JasmineOperand i = jasmine_variable(jasmine_current_function(builder));

                JasmineBlock loop = jasmine_add_block(func), continuation = jasmine_add_block(func);
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, length, genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, loop));

                jasmine_builder_set_block(builder, loop);
                assert(needsConstructor(module, type.asArray().elementType()));
                JasmineOperand element = jasmine_variable(func);
                jasmine_append_offset_index(builder, genCtx.lower(type.asArray().elementType()), element, dst, genCtx.sizeType(), i);
                generateConstructor(genCtx, builder, type.asArray().elementType(), element);
                jasmine_append_add(builder, genCtx.sizeType(), i, i, jasmine_imm(func, 1));
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, length, genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, loop));

                jasmine_builder_set_block(builder, continuation);
                break;
            }

            case TypeKind::Named: {
                JasmineOperand field = jasmine_variable(func);
                jasmine_append_offset_field(builder, genCtx.lower(type), field, dst, type.asNamed().isCase() ? 1 : 0);
                generateConstructor(genCtx, builder, type.asNamed().innerType(), field);
                break;
            }

            case TypeKind::Tuple:
                for (u32 i = 0; i < type.asTuple().count(); i ++) if (needsConstructor(module, type.asTuple().fieldType(i))) {
                    JasmineOperand field = jasmine_variable(func);
                    jasmine_append_offset_field(builder, genCtx.lower(type), field, dst, i);
                    generateConstructor(genCtx, builder, type.asTuple().fieldType(i), field);
                }
                break;

            case TypeKind::Struct:
                for (u32 i = 0; i < type.asStruct().count(); i ++) if (needsConstructor(module, type.asStruct().fieldType(i))) {
                    JasmineOperand field = jasmine_variable(func);
                    jasmine_append_offset_field(builder, genCtx.lower(type), field, dst, isCase(type) ? i + 1 : i);
                    generateConstructor(genCtx, builder, type.asStruct().fieldType(i), field);
                }
                break;

            case TypeKind::Union: {
                jasmine_append_store_field(builder, getNonUnionCase(genCtx, type), dst, 0, jasmine_imm(func, invalidTagFor(type)));
                break;
            }

            case TypeKind::Var:
            case TypeKind::Range:
                unreachable("Shouldn't see these type kinds at this phase.");
        }
    }

    Symbol ensureConstructor(GenerationContext& genCtx, Type type) {
        auto module = genCtx.module;
        auto existing = module->compilation->constructors.find(type.index);
        if (existing != module->compilation->constructors.end())
            return existing->value;

        array<i8, 256> buffer;
        slice<i8> iter = format((slice<i8>)buffer, "<new.");
        iter = genCtx.mangleType(iter, type);
        iter = format(iter, ">");
        auto namestr = buffer[{0, 256 - iter.size()}];
        Symbol name = module->sym(namestr);

        JasmineFunction ctor = jasmine_create_function(genCtx.output, namestr.data(), namestr.size(), JASMINE_TYPE_VOID, JASMINE_FUNCTION_FLAGS_WEAK);
        jasmine_add_parameter(ctor, JASMINE_TYPE_PTR, "this", 4);
        JasmineOperand x = jasmine_add_parameter(ctor, JASMINE_TYPE_PTR, "x", 1);

        JasmineBuilder builder = jasmine_create_builder(genCtx.output);
        jasmine_builder_set_function(builder, ctor);
        jasmine_builder_set_block(builder, jasmine_add_block(ctor));

        generateConstructor(genCtx, builder, type, x);

        jasmine_append_ret_void(builder);

        if (genCtx.assembly)
            jasmine_compile_function_only(*genCtx.assembly, ctor, module->compilation->optimizationLevel, true);

        module->compilation->destructors.put(type.index, name);
        return name;
    }

    Symbol ensureDestructor(GenerationContext& genCtx, Type type);

    void generateDestructor(RecursionChecker& trace, GenerationContext& genCtx, JasmineBuilder builder, Type type, JasmineOperand src, bool inDedicatedFunction);

    void generateUnionDestructor(RecursionChecker& trace, GenerationContext& genCtx, JasmineBuilder builder, Type type, JasmineOperand src, JasmineOperand tag, bool inDedicatedFunction) {
        Module* module = genCtx.module;
        JasmineFunction func = jasmine_current_function(builder);
        for (u32 i = 0; i < type.asUnion().count(); i ++) if (needsDestructor(module, type.asUnion().caseType(i))) {
            Type caseType = expand(type.asUnion().caseType(i));
            if (caseType.isUnion()) {
                // Since unions just check if we're one of their
                // concrete cases, we don't have to do a typecheck
                // here, we just want to recursively have it generate
                // its own cases. But we don't want to have to reload
                // the tag, so we pass it along.
                generateUnionDestructor(trace, genCtx, builder, caseType, src, tag, inDedicatedFunction);
                continue;
            }

            if (!needsDestructor(module, caseType))
                continue;

            u32 tagValue = caseType.isNamed() ? caseType.asNamed().typeTag() : caseType.asStruct().typeTag();
            JasmineBlock ifMatch = jasmine_add_block(func), continuation = jasmine_add_block(func);

            jasmine_append_br_ne(builder, genCtx.tagType(), tag, jasmine_imm(func, tagValue), genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, ifMatch));

            jasmine_builder_set_block(builder, ifMatch);
            generateDestructor(trace, genCtx, builder, caseType, src, inDedicatedFunction);
            jasmine_append_br(builder, genCtx.addEdgeTo(builder, continuation));

            jasmine_builder_set_block(builder, continuation);
        }
    }

    void generateUnionPointerDestructor(RecursionChecker& trace, GenerationContext& genCtx, JasmineBuilder builder, Type type, JasmineOperand src, JasmineOperand tag, JasmineBlock ifAtom, bool inDedicatedFunction) {
        Module* module = genCtx.module;
        JasmineFunction func = jasmine_current_function(builder);
        for (u32 i = 0; i < type.asUnion().count(); i ++) {
            Type caseType = expand(type.asUnion().caseType(i));
            if (caseType.isUnion()) {
                generateUnionPointerDestructor(trace, genCtx, builder, caseType, src, tag, ifAtom, inDedicatedFunction);
                continue;
            }

            if (isAtom(caseType)) {
                JasmineBlock continuation = jasmine_add_block(func);
                jasmine_append_br_eq(builder, genCtx.tagType(), tag, jasmine_imm(func, caseType.asNamed().typeTag()), genCtx.addEdgeTo(builder, ifAtom), genCtx.addEdgeTo(builder, continuation));
                jasmine_builder_set_block(builder, continuation);
                continue;
            }
            if (!needsDestructor(module, caseType))
                continue;

            u32 tagValue = caseType.isNamed() ? caseType.asNamed().typeTag() : caseType.asStruct().typeTag();
            JasmineBlock ifMatch = jasmine_add_block(func), continuation = jasmine_add_block(func);

            jasmine_append_br_ne(builder, genCtx.tagType(), tag, jasmine_imm(func, tagValue), genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, ifMatch));

            jasmine_builder_set_block(builder, ifMatch);
            generateDestructor(trace, genCtx, builder, caseType, src, inDedicatedFunction);
            jasmine_append_br(builder, genCtx.addEdgeTo(builder, continuation));

            jasmine_builder_set_block(builder, continuation);
        }
    }

    void generateDestructor(RecursionChecker& trace, GenerationContext& genCtx, JasmineBuilder builder, Type type, JasmineOperand src, bool inDedicatedFunction) {
        auto module = genCtx.module;
        if (!needsDestructor(module, type))
            return;

        auto func = jasmine_current_function(builder);
        type = expand(type);

        if (!shouldGenerateInline(module, type, false, inDedicatedFunction)
            || trace.contains(type)) {
            Symbol calleeSym = ensureDestructor(genCtx, type);
            auto calleeName = module->str(calleeSym);
            auto callee = jasmine_function_ref(func, calleeName.data(), calleeName.size());
            auto functype = jasmine_make_function_type(genCtx.output, &JASMINE_TYPE_PTR, 1, JASMINE_TYPE_VOID);
            jasmine_append_call_void(builder, functype, callee, &src, 1);
            return;
        }

        RecursionCheckerScope scope(trace, type);

        switch (type.kind()) {
            case TypeKind::Primitive:
            case TypeKind::Numeric:
            case TypeKind::Function:
                unreachable("Shouldn't have reached here - none of these types should ever need a destructor.");

            case TypeKind::Pointer:
                if (type.asPtr().isOwn()) {
                    JasmineBlock free = jasmine_add_block(func), continuation = jasmine_add_block(func);
                    JasmineOperand ptrval = jasmine_variable(func);
                    jasmine_append_load(builder, genCtx.lower(type), ptrval, src);
                    jasmine_append_br_eq(builder, genCtx.lower(type), ptrval, jasmine_imm(func, 0), genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, free));

                    jasmine_builder_set_block(builder, free);

                    if (expand(type.asPtr().elementType()).isUnion()) {
                        JasmineOperand tag = jasmine_variable(func);
                        jasmine_append_load_field(builder, getNonUnionCase(genCtx, expand(type.asPtr().elementType())), tag, ptrval, 0);
                        generateUnionPointerDestructor(trace, genCtx, builder, expand(type.asPtr().elementType()), ptrval, tag, continuation, inDedicatedFunction);
                    } else
                        generateDestructor(trace, genCtx, builder, type.asPtr().elementType(), ptrval, inDedicatedFunction);
                    jasmine_append_call_void(builder, genCtx.getMemoryFreeType(), jasmine_function_ref(func, "memory.free", 11), &ptrval, 1);
                    jasmine_append_br(builder, genCtx.addEdgeTo(builder, continuation));

                    jasmine_builder_set_block(builder, continuation);
                }
                break;

            case TypeKind::Slice:
                // Ditto for the data fields in uninit own slices.
                if (type.asSlice().isOwn()) {
                    JasmineBlock free = jasmine_add_block(func), continuation = jasmine_add_block(func);
                    JasmineOperand data = jasmine_variable(func);
                    jasmine_append_load_field(builder, genCtx.lower(type), data, src, 0);
                    jasmine_append_br_eq(builder, JASMINE_TYPE_PTR, data, jasmine_imm(func, 0), genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, free));

                    jasmine_builder_set_block(builder, free);

                    if (needsDestructor(module, type.asSlice().elementType())) {
                        // We want to actually iterate through every element.
                        JasmineBlock loop = jasmine_add_block(func), freeContinuation = jasmine_add_block(func);
                        JasmineOperand size = jasmine_variable(func), i = jasmine_variable(func);
                        jasmine_append_load_field(builder, genCtx.lower(type), size, src, 1);
                        jasmine_append_mov(builder, genCtx.sizeType(), i, jasmine_imm(func, 0));
                        jasmine_append_br_ge(builder, genCtx.sizeType(), i, size, genCtx.addEdgeTo(builder, freeContinuation), genCtx.addEdgeTo(builder, loop));

                        jasmine_builder_set_block(builder, loop);
                        JasmineOperand element = jasmine_variable(func);
                        jasmine_append_offset_index(builder, genCtx.lower(type.asSlice().elementType()), element, data, genCtx.sizeType(), i);
                        generateDestructor(trace, genCtx, builder, type.asSlice().elementType(), element, inDedicatedFunction);
                        jasmine_append_add(builder, genCtx.sizeType(), i, i, jasmine_imm(func, 1));
                        jasmine_append_br_ge(builder, genCtx.sizeType(), i, size, genCtx.addEdgeTo(builder, freeContinuation), genCtx.addEdgeTo(builder, loop));

                        jasmine_builder_set_block(builder, freeContinuation);
                    }

                    jasmine_append_call_void(builder, genCtx.getMemoryFreeType(), jasmine_function_ref(func, "memory.free", 11), &data, 1);
                    jasmine_append_br(builder, genCtx.addEdgeTo(builder, continuation));

                    jasmine_builder_set_block(builder, continuation);
                }
                break;

            case TypeKind::Array: {
                JasmineOperand length = jasmine_imm(jasmine_current_function(builder), type.asArray().length());
                JasmineOperand i = jasmine_variable(jasmine_current_function(builder));

                JasmineBlock loop = jasmine_add_block(func), continuation = jasmine_add_block(func);
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, length, genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, loop));

                jasmine_builder_set_block(builder, loop);
                assert(needsDestructor(module, type.asArray().elementType()));
                JasmineOperand element = jasmine_variable(func);
                jasmine_append_offset_index(builder, genCtx.lower(type.asArray().elementType()), element, src, genCtx.sizeType(), i);
                generateDestructor(trace, genCtx, builder, type.asArray().elementType(), element, inDedicatedFunction);
                jasmine_append_add(builder, genCtx.sizeType(), i, i, jasmine_imm(func, 1));
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, length, genCtx.addEdgeTo(builder, continuation), genCtx.addEdgeTo(builder, loop));

                jasmine_builder_set_block(builder, continuation);
                break;
            }

            case TypeKind::Named: {
                JasmineOperand field = jasmine_variable(func);
                jasmine_append_offset_field(builder, genCtx.lower(type), field, src, type.asNamed().isCase() ? 1 : 0);
                generateDestructor(trace, genCtx, builder, type.asNamed().innerType(), field, inDedicatedFunction);
                break;
            }

            case TypeKind::Tuple:
                for (u32 i = 0; i < type.asTuple().count(); i ++) if (needsDestructor(module, type.asTuple().fieldType(i))) {
                    JasmineOperand field = jasmine_variable(func);
                    jasmine_append_offset_field(builder, genCtx.lower(type), field, src, i);
                    generateDestructor(trace, genCtx, builder, type.asTuple().fieldType(i), field, inDedicatedFunction);
                }
                break;

            case TypeKind::Struct:
                for (u32 i = 0; i < type.asStruct().count(); i ++) if (needsDestructor(module, type.asStruct().fieldType(i))) {
                    JasmineOperand field = jasmine_variable(func);
                    jasmine_append_offset_field(builder, genCtx.lower(type), field, src, isCase(type) ? i + 1 : i);
                    generateDestructor(trace, genCtx, builder, type.asStruct().fieldType(i), field, inDedicatedFunction);
                }
                break;

            case TypeKind::Union: {
                JasmineOperand tag = jasmine_variable(func);
                jasmine_append_load_field(builder, getNonUnionCase(genCtx, type), tag, src, 0);
                generateUnionDestructor(trace, genCtx, builder, type, src, tag, inDedicatedFunction);
                break;
            }

            case TypeKind::Var:
            case TypeKind::Range:
                unreachable("Shouldn't see these type kinds at this phase.");
        }
    }

    Symbol ensureDestructor(GenerationContext& genCtx, Type type) {
        auto module = genCtx.module;
        auto existing = module->compilation->destructors.find(type.index);
        if (existing != module->compilation->destructors.end())
            return existing->value;

        array<i8, 256> buffer;
        slice<i8> iter = format((slice<i8>)buffer, "<del.");
        iter = genCtx.mangleType(iter, type);
        iter = format(iter, ">");
        auto namestr = buffer[{0, 256 - iter.size()}];
        Symbol name = module->sym(namestr);
        JasmineFunction dtor = jasmine_create_function(genCtx.output, namestr.data(), namestr.size(), JASMINE_TYPE_VOID, JASMINE_FUNCTION_FLAGS_WEAK);
        JasmineOperand x = jasmine_add_parameter(dtor, JASMINE_TYPE_PTR, "x", 1);

        JasmineBuilder builder = jasmine_create_builder(genCtx.output);
        jasmine_builder_set_function(builder, dtor);
        jasmine_builder_set_block(builder, jasmine_add_block(dtor));

        module->compilation->destructors.put(type.index, name);

        RecursionChecker checker;
        generateDestructor(checker, genCtx, builder, type, x, true);

        jasmine_append_ret_void(builder);

        if (genCtx.assembly)
            jasmine_compile_function_only(*genCtx.assembly, dtor, module->compilation->optimizationLevel, true);

        return name;
    }

    bool canInitializeStatically(AST init, Type destType) {
        switch (init.kind()) {
            case ASTKind::Int:
            case ASTKind::Bool:
            case ASTKind::Char:
            case ASTKind::Unsigned:
            case ASTKind::Float:
                return true; // Constants can always be embedded in static sections.
            case ASTKind::Global:
                return init.module->globals[init.variable()].kind == VariableInfo::Function;
            case ASTKind::AddressOf:
                return destType.isPtr() && init.child(0).kind() == ASTKind::Global;
            case ASTKind::Paren:
                return canInitializeStatically(init.child(0), destType);
            case ASTKind::Construct: {
                Type type = typeOf(init);
                if (type.isStruct()) {
                    // TODO: Support more than just fieldwise initializers.
                    assert(init.arity() == type.asStruct().count() + 1);
                    for (auto [i, child] : enumerate(init.children(1)))
                        if (!canInitializeStatically(child, type.asStruct().fieldType(i)))
                            return false;
                    return true;
                } else if (type.isNamed()) {
                    if (type.asNamed().innerType() == Void)
                        return true;
                    assert(init.arity() == 1);
                    if (!canInitializeStatically(init.child(1), type.asNamed().innerType()))
                        return false;
                    return true;
                } else if (type.isUnion())
                    unreachable("TODO: Implement union types.");
                else
                    return false; // We don't support other constructors/conversions at the moment.
            }
            case ASTKind::String:
                return true;
            case ASTKind::List: {
                auto elementType = typeOf(init).asArray().elementType();
                for (AST child : init)
                    if (!canInitializeStatically(child, elementType))
                        return false;
                return true;
            }
            case ASTKind::TypeField:
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::GenericInst:
                return true; // It's either an atom or we broke something. We can catch it in the later call once we have a Function handy.
            default:
                return false;
        }
    }

    JasmineValue createStaticInitializer(GenerationContext& genCtx, AST init, Type destType);

    template<typename T>
    JasmineValue createIntArrayValue(GenerationContext& genCtx, AST init, Type elementType, JasmineValue(*func)(JasmineModule, const T*, size_t)) {
        vec<T, 8> initializers;
        for (u32 i = 0; i < init.arity(); i ++) {
            auto value = createStaticInitializer(genCtx, init.child(i), elementType);
            initializers.push(jasmine_get_integer_value(genCtx.output, value));
        }
        return func(genCtx.output, initializers.begin(), initializers.size());
    }

    inline bool isAddrExpr(AST ast) {
        switch (ast.kind()) {
            case ASTKind::AddrIndex:
            case ASTKind::EnsureAddrIndex:
            case ASTKind::AddrField:
            case ASTKind::EnsureAddrField:
            case ASTKind::AddressOf:
                return true;
            default:
                return false;
        }
    }

    JasmineValue createStaticInitializer(GenerationContext& genCtx, AST init, Type destType) {
        switch (init.kind()) {
            case ASTKind::Int:
                assert(destType.isNum());
                if (destType == init.module->f32Type())
                    return jasmine_f32_value(genCtx.output, init.intConst());
                else if (destType == init.module->f64Type())
                    return jasmine_f64_value(genCtx.output, init.intConst());
                return jasmine_integer_value(genCtx.output, genCtx.lower(destType), init.intConst());
            case ASTKind::Unsigned:
                assert(destType.isNum());
                if (destType == init.module->f32Type())
                    return jasmine_f32_value(genCtx.output, init.uintConst());
                else if (destType == init.module->f64Type())
                    return jasmine_f64_value(genCtx.output, init.uintConst());
                return jasmine_integer_value(genCtx.output, genCtx.lower(destType), i64(init.uintConst()));
            case ASTKind::Float:
                return destType == init.module->f32Type()
                    ? jasmine_f32_value(genCtx.output, init.floatConst())
                    : jasmine_f64_value(genCtx.output, init.floatConst());
            case ASTKind::Bool:
                return jasmine_integer_value(genCtx.output, genCtx.lower(destType), init.boolConst() ? 1 : 0);
            case ASTKind::Char:
                return jasmine_integer_value(genCtx.output, genCtx.lower(destType), init.charConst());
            case ASTKind::Global:
                assert(init.module->globals[init.variable()].kind == VariableInfo::Function);
                return genCtx.funcrefValue(init.module->str(init.module->globals[init.variable()].name));
            case ASTKind::AddressOf:
                assert(destType.isPtr());
                assert(init.child(0).kind() == ASTKind::Global);
                return genCtx.globalValue(init.child(0).variable());
            case ASTKind::Paren:
                return createStaticInitializer(genCtx, init, destType);
            case ASTKind::Construct: {
                Type type = typeOf(init);
                JasmineValue value;
                if (type.isNamed()) {
                    JasmineValue values[2];
                    bool isCase = type.asNamed().isCase();
                    bool isVoid = type.asNamed().innerType() == Void;
                    if (isCase) {
                        genCtx.lower(type); // Needed to ensure our type tag has been assigned.
                        values[0] = jasmine_integer_value(genCtx.output, genCtx.tagType(), type.asNamed().typeTag());
                    }
                    if (!isVoid)
                        values[1] = createStaticInitializer(genCtx, init.child(1), expand(type.asNamed().innerType()));
                    JasmineValue* start = isCase ? values : values + 1;
                    JasmineValue* end = isVoid ? values + 2 : values + 1;
                    value = jasmine_struct_value(genCtx.output, genCtx.lower(type), start, end - start);
                } else if (type.isStruct()) {
                    auto structType = type.asStruct();
                    vec<JasmineValue, 8> initValues;
                    if (type.asStruct().isCase()) {
                        genCtx.lower(type); // Needed to ensure our type tag has been assigned.
                        initValues.push(jasmine_integer_value(genCtx.output, genCtx.tagType(), structType.typeTag()));
                    }
                    for (u32 i = 0; i < structType.count(); i ++)
                        initValues.push(createStaticInitializer(genCtx, init.child(i + 1), expand(structType.fieldType(i))));
                    value = jasmine_struct_value(genCtx.output, genCtx.lower(structType), initValues.begin(), initValues.size());
                } else if (type.isUnion())
                    unreachable("Union types should not be directly constructed.");
                else
                    unreachable("Found unsupported type ", type, " for static construction.");
                if (destType.isUnion())
                    value = jasmine_union_value(genCtx.output, genCtx.lower(destType), value);
                return value;
            }
            case ASTKind::String: {
                auto text = init.module->str(init.stringConst());
                JasmineValue value;
                if (destType.isSlice()) {
                    array<JasmineValue, 2> values;
                    values[0] = text.size() == 0 ? jasmine_integer_value(genCtx.output, JASMINE_TYPE_PTR, 0) : genCtx.stringRefValue(init.stringConst());
                    values[1] = jasmine_integer_value(genCtx.output, genCtx.sizeType(), text.size());
                    value = jasmine_struct_value(genCtx.output, genCtx.lower(destType), values.begin(), values.size());
                } else
                    value = jasmine_i8_array_value(genCtx.output, (const int8_t*)text.data(), text.size());
                return value;
            }

            case ASTKind::List: {
                Type elementType;
                if (destType.isSlice())
                    elementType = expand(destType.asSlice().elementType());
                else
                    elementType = expand(destType.asArray().elementType());
                Module* module = init.module;
                JasmineValue value;
                if (elementType == module->i8Type() || elementType == module->u8Type())
                    value = createIntArrayValue<int8_t>(genCtx, init, module->i8Type(), jasmine_i8_array_value);
                else if (elementType == module->i16Type() || elementType == module->u16Type())
                    value = createIntArrayValue<int16_t>(genCtx, init, module->i16Type(), jasmine_i16_array_value);
                else if (elementType == module->i32Type() || elementType == module->u32Type() || elementType == module->charType())
                    value = createIntArrayValue<int32_t>(genCtx, init, module->i32Type(), jasmine_i32_array_value);
                else if (elementType == module->i64Type() || elementType == module->u64Type())
                    value = createIntArrayValue<int64_t>(genCtx, init, module->i64Type(), jasmine_i64_array_value);
                else if (elementType == module->f32Type()) {
                    vec<f32, 8> initializers;
                    for (u32 i = 0; i < init.arity(); i ++) {
                        auto value = createStaticInitializer(genCtx, init.child(i), elementType);
                        initializers.push(jasmine_get_f32_value(genCtx.output, value));
                    }
                    value = jasmine_f32_array_value(genCtx.output, initializers.begin(), initializers.size());
                } else if (elementType == module->f64Type()) {
                    vec<f64, 8> initializers;
                    for (u32 i = 0; i < init.arity(); i ++) {
                        auto value = createStaticInitializer(genCtx, init.child(i), elementType);
                        initializers.push(jasmine_get_f64_value(genCtx.output, value));
                    }
                    value = jasmine_f64_array_value(genCtx.output, initializers.begin(), initializers.size());
                } else {
                    vec<JasmineValue, 8> initializers;
                    for (u32 i = 0; i < init.arity(); i ++)
                        initializers.push(createStaticInitializer(genCtx, init.child(i), elementType));
                    value = jasmine_value_array_value(genCtx.output, genCtx.lower(elementType), initializers.begin(), initializers.size());
                }
                if (destType.isSlice()) {
                    array<i8, 64> buf;
                    auto name = prints(buf, ".array ", genCtx.nextAnonArrayId(), '.');
                    jasmine_define_static(genCtx.output, jasmine_make_array_type(genCtx.output, genCtx.lower(elementType), init.arity()), name.data(), name.size(), value);
                    array<JasmineValue, 2> values;
                    values[0] = jasmine_static_ref_value(genCtx.output, name.data(), name.size());
                    values[1] = jasmine_integer_value(genCtx.output, genCtx.sizeType(), init.arity());
                    value = jasmine_struct_value(genCtx.output, genCtx.lower(destType), values.begin(), values.size());
                }
                return value;
            }

            case ASTKind::TypeField:
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::GenericInst: {
                Type type = evaluateType(genCtx.module, genCtx.func(), init);
                if (isAtom(type)) {
                    genCtx.ensureTypeTag(type);
                    if (destType.isPtr())
                        return genCtx.atomRefValue(type); // It's a static/data ref, so natively a pointer.
                    auto value = jasmine_integer_value(genCtx.output, genCtx.tagType(), type.asNamed().typeTag());
                    if (destType.isUnion())
                        value = jasmine_union_value(genCtx.output, genCtx.lower(destType), value);
                    return value;
                }
                unreachable("Non-atom typenames are not permitted in value position.");
            }

            default:
                unreachable("Tried to create static initializer value from invalid node ", init);
        }
    }

    JasmineOperand generate(GenerationContext& genCtx, JasmineBuilder builder, AST ast, Type destType) {
        JasmineType resultType;
        JasmineOperand value, lhs, rhs, result;
        Module* module = ast.module;

        if (genCtx.isUnreachable)
            return JASMINE_INVALID_OPERAND;

        bool printComments = false;
        if UNLIKELY(config::jasmineASTComments && !ast.isLeaf() && ast.kind() != ASTKind::TopLevel && ast.kind() != ASTKind::Do && ast.kind() != ASTKind::FunDecl) {
            i8 buffer[1024];
            slice<i8> output = { buffer, 1024 };
            for (u32 i = 0; i < genCtx.expressionDepth; i ++)
                output = format(output, ' ');
            output = format(output, ASTWithDepth { ast, 2 });
            jasmine_append_comment(builder, buffer, 1024 - output.size());
            printComments = true;
        }
        ExpressionDepthScope expressionDepth(genCtx, printComments);

        switch (ast.kind()) {
            case ASTKind::Bool:
                return genCtx.imm(ast.boolConst() ? 1 : 0);

            case ASTKind::Char:
                return genCtx.imm(ast.charConst());

            case ASTKind::Unsigned:
                assert(destType.isNum());
                if (destType == module->f32Type())
                    return genCtx.f32imm(ast.uintConst());
                else if (destType == module->f64Type())
                    return genCtx.f64imm(ast.uintConst());
                return genCtx.imm(bitcast<i64>(ast.uintConst()));

            case ASTKind::Int:
                assert(destType.isNum());
                if (destType == module->f32Type())
                    return genCtx.f32imm(ast.intConst());
                else if (destType == module->f64Type())
                    return genCtx.f64imm(ast.intConst());
                return genCtx.imm(ast.intConst());

            case ASTKind::Float:
                if (destType == F32)
                    return genCtx.f32imm(ast.floatConst());
                else
                    return genCtx.f64imm(ast.floatConst());

            case ASTKind::Capture: {
                auto function = genCtx.func();
                auto result = genCtx.temp();
                u32 addend = function->isCoroutine ? 2 : 0;
                if (function->captures[ast.variable()].byRef) {
                    auto ptr = genCtx.temp();
                    jasmine_append_load_field(builder, genCtx.lower(function->type()), ptr, genCtx.closure(), ast.variable() + addend);
                    jasmine_append_load(builder, genCtx.lower(function->captures[ast.variable()].type), result, ptr);
                } else
                    jasmine_append_load_field(builder, genCtx.lower(function->type()), result, genCtx.closure(), ast.variable() + addend);
                return coerce(genCtx, builder, destType, ast.module->type(function->captures[ast.variable()].type), result);
            }

            case ASTKind::Local: {
                const auto& varInfo = ast.varInfo(genCtx.func());
                if (varInfo.decl != InvalidNode && genCtx.module->node(varInfo.decl).kind() == ASTKind::FunDecl) {
                    // Function with known def - we should reference its symbol directly.
                    auto name = genCtx.module->str(genCtx.mangledName(module, module->node(varInfo.decl).function()));
                    return coerce(genCtx, builder, destType, ast.module->type(varInfo.type), genCtx.funcref(name));
                }
                return coerce(genCtx, builder, destType, ast.module->type(varInfo.type), genCtx.local(ast.variable()));
            }

            case ASTKind::ResolvedFunction: {
                Function* function = expand(ast.resolvedFunction());
                auto name = genCtx.module->str(genCtx.mangledName(module, function));
                auto closure = ::load<JasmineOperand>(&function->jasmineClosureVar);
                return coerce(genCtx, builder, destType, function->type(), closure);
            }

            case ASTKind::EnsureFunction:
                result = generate(genCtx, builder, ast.child(0), typeOf(ast));
                return coerce(genCtx, builder, destType, typeOf(ast), result);

            case ASTKind::Global: {
                const auto& varInfo = ast.varInfo(genCtx.func());
                auto name = genCtx.module->str(varInfo.name);
                auto globalType = expand(ast.module->type(varInfo.type));
                auto loweredType = genCtx.lower(globalType);
                if (varInfo.decl != InvalidNode && genCtx.module->node(varInfo.decl).kind() == ASTKind::FunDecl) {
                    // Function with known def - we should reference its symbol directly.
                    auto name = genCtx.module->str(genCtx.mangledName(module, module->node(varInfo.decl).function()));
                    return coerce(genCtx, builder, destType, ast.module->type(varInfo.type), genCtx.funcref(name));
                }

                if (varInfo.kind == VariableKind::Temp)
                    return coerce(genCtx, builder, destType, ast.module->type(varInfo.type), genCtx.local(ast.variable()));

                // We need to maintain lvalue semantics if the destination is
                // also a reference type. Loading eagerly won't work - imagine
                // we have a global array, and want to coerce it to a slice.
                // Since this is behavior somewhat unique to global variables,
                // we add special checking for it here.
                if (expand(destType).isSlice() && globalType.isArray())
                    return generateGetSlice(genCtx, builder, globalType, AccessBase::global(genCtx.staticref(name)), none<JasmineOperand>(), none<JasmineOperand>());

                auto dest = genCtx.temp();
                jasmine_append_load(builder, loweredType, dest, genCtx.staticref(name));
                return coerce(genCtx, builder, destType, globalType, dest);
            }

            case ASTKind::Paren:
                return generate(genCtx, builder, ast.child(0), destType);

            case ASTKind::Add:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_add);
            case ASTKind::Sub:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_sub);
            case ASTKind::Mul:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_mul);
            case ASTKind::Div:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_div);
            case ASTKind::Rem:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_rem);
            case ASTKind::Exp:
                return generateExp(genCtx, builder, ast.child(0), ast.child(1), typeOf(ast), destType);
            case ASTKind::Plus:
                return generate(genCtx, builder, ast.child(0), destType);
            case ASTKind::Minus:
                return generateUnary(genCtx, builder, ast, destType, jasmine_append_neg);
            case ASTKind::BitAnd:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_and);
            case ASTKind::BitOr:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_or);
            case ASTKind::BitXor:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_xor);
            case ASTKind::BitShl:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_shl);
            case ASTKind::BitShr:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_shr);
            case ASTKind::BitRol:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_rol);
            case ASTKind::BitRor:
                return generateBinary(genCtx, builder, ast, destType, jasmine_append_ror);
            case ASTKind::BitNot:
                return generateUnary(genCtx, builder, ast, destType, jasmine_append_not);
            case ASTKind::Less:
                return generateCompare(genCtx, builder, ast, destType, jasmine_append_is_lt);
            case ASTKind::LessEq:
                return generateCompare(genCtx, builder, ast, destType, jasmine_append_is_le);
            case ASTKind::Greater:
                return generateCompare(genCtx, builder, ast, destType, jasmine_append_is_gt);
            case ASTKind::GreaterEq:
                return generateCompare(genCtx, builder, ast, destType, jasmine_append_is_ge);
            case ASTKind::Equal:
                return generateCompare(genCtx, builder, ast, destType, jasmine_append_is_eq);
            case ASTKind::NotEqual:
                return generateCompare(genCtx, builder, ast, destType, jasmine_append_is_ne);
            case ASTKind::AddEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_add);
            case ASTKind::SubEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_sub);
            case ASTKind::MulEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_mul);
            case ASTKind::DivEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_div);
            case ASTKind::RemEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_rem);
            case ASTKind::ExpEq:
                return generateExpAssignment(genCtx, builder, ast);
            case ASTKind::BitAndEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_and);
            case ASTKind::BitOrEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_or);
            case ASTKind::BitXorEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_xor);
            case ASTKind::BitShlEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_shl);
            case ASTKind::BitShrEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_shr);
            case ASTKind::BitRolEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_rol);
            case ASTKind::BitRorEq:
                return generateCompoundAssignment(genCtx, builder, ast, jasmine_append_ror);
            case ASTKind::PreIncr:
            case ASTKind::PreDecr:
            case ASTKind::PostIncr:
            case ASTKind::PostDecr:
                return generateIncrDecr(genCtx, builder, destType, ast);

            case ASTKind::And: {
                auto result = genCtx.temp();
                auto lhs = generate(genCtx, builder, ast.child(0), module->boolType());
                jasmine_append_mov(builder, JASMINE_TYPE_BOOL, result, lhs);

                auto ifTrue = genCtx.addBlock(), continuation = genCtx.addBlock();
                jasmine_append_br_if(builder, JASMINE_TYPE_BOOL, result, genCtx.addEdgeTo(ifTrue), genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, ifTrue);
                auto rhs = generate(genCtx, builder, ast.child(1), module->boolType());
                jasmine_append_mov(builder, JASMINE_TYPE_BOOL, result, rhs);
                jasmine_append_br(builder, genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, continuation);
                return result;
            }

            case ASTKind::Or: {
                auto result = genCtx.temp();
                auto lhs = generate(genCtx, builder, ast.child(0), module->boolType());
                jasmine_append_mov(builder, JASMINE_TYPE_BOOL, result, lhs);

                auto ifFalse = genCtx.addBlock(), continuation = genCtx.addBlock();
                jasmine_append_br_if_not(builder, JASMINE_TYPE_BOOL, result, genCtx.addEdgeTo(ifFalse), genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, ifFalse);
                auto rhs = generate(genCtx, builder, ast.child(1), module->boolType());
                jasmine_append_mov(builder, JASMINE_TYPE_BOOL, result, rhs);
                jasmine_append_br(builder, genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, continuation);
                return result;
            }

            case ASTKind::Not: {
                auto result = genCtx.temp();
                value = generate(genCtx, builder, ast.child(0), module->boolType());
                jasmine_append_is_eq(builder, JASMINE_TYPE_BOOL, result, value, genCtx.imm(0));
                return result;
            }

            case ASTKind::Call: {
                JasmineOperand callee;
                Type calleeType;
                auto funcType = typeOf(ast, 0);
                bool direct = funcType.isFunc() && funcType.asFunc().isKnownFunction();
                if (direct) {
                    auto func = expand(funcType.asFunc().knownFunction());
                    auto name = module->str(genCtx.mangledName(module, func));
                    calleeType = func->type();
                    callee = genCtx.funcref(name);
                } else {
                    calleeType = typeOf(ast, 0);
                    callee = generate(genCtx, builder, ast.child(0), typeOf(ast, 0));
                }
                const auto& funType = calleeType.asFunc();
                vec<JasmineOperand> args;
                vec<JasmineType> argTypes;
                for (auto [i, arg] : enumerate(ast.children(1))) {
                    Type param = expand(funType.parameterType(i));
                    auto value = generate(genCtx, builder, arg, param);
                    if (!genCtx.isEmptyType(param)) {
                        args.push(value);
                        argTypes.push(genCtx.lower(funType.parameterType(i)));
                    }
                }
                if (!direct) {
                    auto pair = callee, tmp = genCtx.temp();
                    callee = genCtx.temp();
                    jasmine_append_get_field(builder, genCtx.lower(calleeType), tmp, pair, 1);
                    args.push(tmp);
                    argTypes.push(JASMINE_TYPE_PTR);
                    jasmine_append_get_field(builder, genCtx.lower(calleeType), callee, pair, 0);
                } else if (funcType.asFunc().knownFunction()->captures.size() > 0) {
                    auto tmp = genCtx.temp();
                    auto closure = generate(genCtx, builder, ast.child(0), calleeType);
                    jasmine_append_addr(builder, genCtx.lower(calleeType), tmp, closure);
                    args.push(tmp);
                    argTypes.push(JASMINE_TYPE_PTR);
                }
                auto loweredFunc = jasmine_make_function_type(genCtx.output, argTypes.data(), argTypes.size(), genCtx.lower(funType.returnType()));
                if (expand(funType.returnType()) == Void) {
                    jasmine_append_call_void(builder, loweredFunc, callee, args.data(), args.size());
                    return JASMINE_INVALID_OPERAND;
                } else {
                    JasmineOperand result = genCtx.temp();
                    jasmine_append_call(builder, loweredFunc, result, callee, args.data(), args.size());
                    return coerce(genCtx, builder, destType, expand(funType.returnType()), result);
                }
            }

            case ASTKind::New: {
                auto type = typeOf(ast);
                auto elementType = type.asPtr().elementType();
                auto initType = ast.child(0).missing() ? elementType : typeOf(ast, 0);

                if (isAtom(initType)) // Atoms don't need to be allocated.
                    return genCtx.atomRef(initType);
                auto size = genCtx.sizeOf(elementType);
                result = genCtx.temp();
                jasmine_append_call(builder, genCtx.getMemoryAllocType(), result, genCtx.funcref(cstring("memory.alloc")), &size, 1);

                if (!ast.child(0).missing()) {
                    bool didSpecialInit = false;
                    if (ast.child(0).kind() == ASTKind::Construct) {
                        auto initType = typeOf(ast, 0);
                        if (initType.isStruct()) {
                            auto structType = initType.asStruct();
                            auto loweredStruct = genCtx.lower(structType);
                            if (structType.isCase())
                                jasmine_append_store_field(builder, loweredStruct, result, 0, genCtx.imm(structType.typeTag()));
                            for (u32 i = 0; i < structType.count(); i ++) {
                                JasmineOperand field = generate(genCtx, builder, ast.child(0).child(i + 1), expand(structType.fieldType(i)));
                                jasmine_append_store_field(builder, loweredStruct, result, structType.isCase() ? i + 1 : i, field);
                            }
                            didSpecialInit = true;
                        } else if (initType.isNamed()) {
                            auto namedType = initType.asNamed();
                            auto loweredNamed = genCtx.lower(namedType);
                            JasmineOperand field = generate(genCtx, builder, ast.child(0).child(1), namedType.innerType());
                            if (namedType.isCase())
                                jasmine_append_store_field(builder, loweredNamed, result, 0, genCtx.imm(namedType.typeTag()));
                            jasmine_append_store_field(builder, loweredNamed, result, namedType.isCase() ? 1 : 0, field);
                            didSpecialInit = true;
                        }
                    }
                    if (!didSpecialInit) {
                        value = generate(genCtx, builder, ast.child(0), typeOf(ast, 0));
                        jasmine_append_store(builder, genCtx.lower(elementType), result, value);
                    }
                }
                return result;
            }

            case ASTKind::NewArray: {
                auto type = typeOf(ast);
                auto elementType = type.asSlice().elementType();
                value = generate(genCtx, builder, ast.child(0), module->u64Type());
                auto size = genCtx.temp(), ptr = genCtx.temp(), result = genCtx.temp();

                jasmine_append_mul(builder, genCtx.sizeType(), size, value, genCtx.sizeOf(elementType));
                jasmine_append_call(builder, genCtx.getMemoryAllocType(), ptr, genCtx.funcref(cstring("memory.alloc")), &size, 1);
                jasmine_append_set_field(builder, genCtx.lower(type), result, 0, ptr);
                jasmine_append_set_field(builder, genCtx.lower(type), result, 1, value);
                return result;
            }

            case ASTKind::Del: {
                Type child = typeOf(ast, 0);
                value = generate(genCtx, builder, ast.child(0), typeOf(ast, 0));
                if (!isAddrExpr(ast.child(0))) {
                    JasmineOperand addr = genCtx.temp();
                    jasmine_append_addr(builder, JASMINE_TYPE_PTR, addr, value);
                    value = addr;
                }
                RecursionChecker checker;
                generateDestructor(checker, genCtx, builder, child, value, false);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::DelExpr: {
                // This is the expression we're wrapping - don't do anything about it.
                value = generate(genCtx, builder, ast.child(0), destType);

                // Everything else is stuff we're gonna destroy.
                for (u32 i = 1; i < ast.arity(); i ++) {
                    Type child = typeOf(ast, i);
                    auto var = generate(genCtx, builder, ast.child(i), typeOf(ast, i));
                    if (!isAddrExpr(ast.child(i))) {
                        JasmineOperand addr = genCtx.temp();
                        jasmine_append_addr(builder, JASMINE_TYPE_PTR, addr, var);
                        var = addr;
                    }
                    RecursionChecker checker;
                    generateDestructor(checker, genCtx, builder, child, var, false);
                }
                return value;
            }

            case ASTKind::String: {
                auto sym = ast.stringConst();
                auto text = ast.module->str(sym);
                auto value = genCtx.stringRef(sym);
                result = genCtx.temp();
                if (text.size() > 0)
                    jasmine_append_load(builder, jasmine_make_array_type(genCtx.output, JASMINE_TYPE_I8, module->str(sym).size()), result, value);
                if (destType.isSlice()) {
                    auto tmp = result;
                    auto addr = genCtx.temp();
                    result = genCtx.temp();
                    auto loweredSlice = genCtx.lower(destType);
                    if (text.size() > 0) {
                        jasmine_append_addr(builder, JASMINE_TYPE_PTR, addr, tmp);
                        jasmine_append_set_field(builder, loweredSlice, result, 0, addr);
                    } else
                        jasmine_append_set_field(builder, loweredSlice, result, 0, genCtx.imm(0));
                    jasmine_append_set_field(builder, loweredSlice, result, 1, genCtx.imm(module->str(sym).size()));
                }
                return result;
            }

            case ASTKind::Tuple: {
                if (destType == Void)
                    return JASMINE_INVALID_OPERAND;
                auto tupleType = destType.asTuple();
                auto loweredTuple = genCtx.lower(tupleType);
                auto result = genCtx.temp();
                for (u32 i = 0; i < tupleType.count(); i ++) {
                    auto init = generate(genCtx, builder, ast.child(i), expand(tupleType.fieldType(i)));
                    jasmine_append_set_field(builder, loweredTuple, result, i, init);
                }
                return result;
            }

            case ASTKind::List: {
                u32 minLength = 0;
                bool isDynamic = false;
                for (AST child : ast) {
                    if (child.kind() == ASTKind::Splat)
                        isDynamic = true;
                    else
                        minLength ++;
                }
                assert(!isDynamic); // TODO: Dynamic array constructors.

                result = genCtx.temp();
                auto baseType = typeOf(ast);
                Type elementType;
                if (baseType.isArray())
                    elementType = expand(baseType.asArray().elementType());
                else
                    elementType = expand(baseType.asSlice().elementType());
                auto loweredElement = genCtx.lower(elementType);

                jasmine_append_var(builder, jasmine_make_array_type(genCtx.output, loweredElement, minLength), result);
                for (auto [i, child] : enumerate(ast)) {
                    auto element = generate(genCtx, builder, child, elementType);
                    jasmine_append_set_index(builder, loweredElement, result, genCtx.sizeType(), genCtx.imm(i), element);
                }

                if (baseType.isSlice()) {
                    auto tmp = result;
                    auto addr = genCtx.temp();
                    result = genCtx.temp();
                    auto loweredSlice = genCtx.lower(destType);
                    jasmine_append_addr(builder, JASMINE_TYPE_PTR, addr, tmp);
                    jasmine_append_set_field(builder, loweredSlice, result, 0, addr);
                    jasmine_append_set_field(builder, loweredSlice, result, 1, genCtx.imm(minLength));
                }

                return coerce(genCtx, builder, destType, baseType, result);
            }

            case ASTKind::Construct: {
                auto type = typeOf(ast);
                if (type.isNum() || type == Char) {
                    JasmineOperand result = genCtx.temp();
                    value = generate(genCtx, builder, ast.child(1), typeOf(ast, 1));
                    jasmine_append_convert(builder, genCtx.lower(type), result, genCtx.lower(typeOf(ast, 1)), value);
                    return coerce(genCtx, builder, destType, type, result);
                } else if (type.isStruct()) {
                    auto structType = type.asStruct();
                    auto loweredStruct = genCtx.lower(type);
                    result = genCtx.temp();
                    if (structType.isCase())
                        jasmine_append_set_field(builder, loweredStruct, result, 0, genCtx.imm(structType.typeTag()));
                    for (u32 i = 0; i < structType.count(); i ++) {
                        JasmineOperand field = generate(genCtx, builder, ast.child(i + 1), expand(structType.fieldType(i)));
                        jasmine_append_set_field(builder, loweredStruct, result, structType.isCase() ? i + 1 : i, field);
                    }
                    return coerce(genCtx, builder, destType, type, result);
                } else if (type.isNamed()) {
                    auto namedType = type.asNamed();
                    auto loweredStruct = genCtx.lower(type);

                    if (isAtom(type)) {
                        auto impl = genCtx.atomRef(type);
                        if (destType.isPtr())
                            return impl; // It's a static/data ref, so natively a pointer.
                        auto val = genCtx.temp();
                        jasmine_append_load(builder, genCtx.lower(type), val, impl);
                        return coerce(genCtx, builder, destType, type, val);
                    }

                    result = genCtx.temp();
                    JasmineOperand field = generate(genCtx, builder, ast.child(1), namedType.innerType());
                    if (namedType.isCase())
                        jasmine_append_set_field(builder, loweredStruct, result, 0, genCtx.imm(namedType.typeTag()));
                    jasmine_append_set_field(builder, loweredStruct, result, namedType.isCase() ? 1 : 0, field);
                    return coerce(genCtx, builder, destType, type, result);
                } else if (type.isPtr()) {
                    return generate(genCtx, builder, ast.child(1), typeOf(ast, 1));
                } else if (type.isSlice()) {
                    return generate(genCtx, builder, ast.child(1), typeOf(ast, 1));
                } else
                    unreachable("Invalid construction ", ast);
            }

            case ASTKind::Yield: {
                Type returnType = expand(ast.function()->type().asFunc().returnType());
                if (!ast.child(0).missing())
                    value = generate(genCtx, builder, ast.child(0), returnType);
                if (returnType != ast.module->voidType())
                    jasmine_append_mov(builder, genCtx.lower(returnType), genCtx.callStack.back().coReturnValue, value);
                jasmine_append_store_field(builder, genCtx.closureType(), genCtx.closure(), 0, genCtx.imm(genCtx.callStack.back().yieldContinuations->size()));
                jasmine_append_br(builder, genCtx.addEdgeTo(genCtx.callStack.back().coReturn));

                auto continuation = jasmine_add_block(jasmine_current_function(builder));
                genCtx.callStack.back().yieldContinuations->push(continuation);
                jasmine_builder_set_block(builder, continuation);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Return: {
                if (ast.child(0).missing()) {
                    genCtx.isUnreachable = true;
                    if (ast.function()->isCoroutine)
                        jasmine_append_br(builder, genCtx.addEdgeTo(genCtx.callStack.back().coReturn));
                    else
                        jasmine_append_ret_void(builder);
                    return JASMINE_INVALID_OPERAND;
                }
                Type returnType = expand(ast.function()->type().asFunc().returnType());
                value = generate(genCtx, builder, ast.child(0), returnType);
                genCtx.isUnreachable = true;
                if (ast.function()->isCoroutine) {
                    if (returnType != ast.module->voidType())
                        jasmine_append_mov(builder, genCtx.lower(returnType), genCtx.callStack.back().coReturnValue, value);
                    jasmine_append_br(builder, genCtx.addEdgeTo(genCtx.callStack.back().coReturn));
                } else if (returnType == ast.module->voidType())
                    jasmine_append_ret_void(builder);
                else
                    jasmine_append_ret(builder, genCtx.lower(returnType), value);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::ConstVarDecl:
                return JASMINE_INVALID_OPERAND;

            case ASTKind::VarDecl:
                if (ast.child(1).kind() == ASTKind::Capture) {
                    assert(ast.function()->isCoroutine);
                    if (!ast.child(2).missing() && ast.child(2).kind() != ASTKind::Uninit && !genCtx.isSizeZeroType(typeOf(ast))) {
                        value = generate(genCtx, builder, ast.child(2), typeOf(ast));
                        jasmine_append_store_field(builder, genCtx.closureType(), genCtx.closure(), ast.child(1).variable() + 2, value);
                    }
                } else if (isNonStaticVar(ast.child(1))) {
                    // Local variable declaration, a simple move.
                    if (ast.child(2).missing() || ast.child(2).kind() == ASTKind::Uninit || genCtx.isSizeZeroType(typeOf(ast)))
                        jasmine_append_var(builder, genCtx.lower(typeOf(ast)), genCtx.local(ast.child(1).variable()));
                    else {
                        value = generate(genCtx, builder, ast.child(2), typeOf(ast));
                        jasmine_append_mov(builder, genCtx.lower(typeOf(ast)), genCtx.local(ast.child(1).variable()), value);
                    }
                } else if (ast.child(1).missing()) {
                    // This is a stub variable, almost certainly a parameter.
                    // We don't need to generate anything.
                } else if (ast.child(1).kind() == ASTKind::Global) {
                    auto varInfo = ast.child(1).varInfo();
                    auto name = ast.module->str(varInfo.name);
                    if (!ast.child(2).missing() && (name.size() < 1 || name[0] != '_') && canInitializeStatically(ast.child(2), typeOf(ast)))
                        jasmine_define_static(genCtx.output, genCtx.lower(typeOf(ast)), name.data(), name.size(), createStaticInitializer(genCtx, ast.child(2), typeOf(ast)));
                    else if (!ast.child(2).missing()) {
                        jasmine_define_static_uninit(genCtx.output, genCtx.lower(typeOf(ast)), name.data(), name.size());
                        if (ast.child(2).kind() != ASTKind::Uninit && !genCtx.isSizeZeroType(typeOf(ast))) {
                            value = generate(genCtx, builder, ast.child(2), typeOf(ast));
                            jasmine_append_store(builder, genCtx.lower(typeOf(ast)), genCtx.global(ast.child(1).variable()), value);
                        }
                    }
                } else {
                    // Must be some kind of pattern!
                    value = generate(genCtx, builder, ast.child(2), typeOf(ast));
                    auto fail = genCtx.addBlock();
                    generatePattern(genCtx, builder, ast.child(1), typeOf(ast), value, fail);

                    auto current = jasmine_current_block(builder);
                    jasmine_builder_set_block(builder, fail);
                    jasmine_append_trap(builder);
                    jasmine_builder_set_block(builder, current);
                }
                return JASMINE_INVALID_OPERAND;

            case ASTKind::Bind: {
                // Always a simple move, even for globals, because we know
                // bind is only used with temp vars and temp vars aren't
                // visible in linking. Counterintuitively we still use
                // genCtx.local() to get the value for this reason.
                value = generate(genCtx, builder, ast.child(1), typeOf(ast));
                auto dest = genCtx.local(ast.child(0).variable());
                if (!genCtx.isEmptyType(typeOf(ast)))
                    jasmine_append_mov(builder, genCtx.lower(typeOf(ast)), genCtx.local(ast.child(0).variable()), value);
                return coerce(genCtx, builder, destType, typeOf(ast), dest);
            }

            case ASTKind::GenericFunDecl: {
                if (ast.scope()->parent->function) {
                    // Nested generic functions do actually need to emit their instantiations inline.
                    AST list = ast.child(1);
                    while (list.kind() == ASTKind::Then) {
                        AST func = list.child(1);
                        if (module->instantiationsToGenerate.contains(func.function()))
                            generate(genCtx, builder, func, module->voidType());
                        list = list.child(0);
                    }
                    AST func = list;
                    if (module->instantiationsToGenerate.contains(func.function()))
                        generate(genCtx, builder, func, module->voidType());
                }
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::FunDecl: {
                if (ast.child(4).kind() != ASTKind::Missing) {
                    auto name = module->str(genCtx.mangledName(module, ast.function()));
                    auto funType = typeOf(ast).asFunc();
                    auto flags = ast.function()->isInstantiation ? JASMINE_FUNCTION_FLAGS_WEAK : JASMINE_FUNCTION_FLAGS_NONE;
                    JasmineFunction func = jasmine_create_function(genCtx.output, name.data(), name.size(), genCtx.lower(funType.returnType()), flags);
                    genCtx.enter(ast.function(), func);
                    vec<JasmineBlock> yieldContinuations;
                    genCtx.callStack.back().yieldContinuations = &yieldContinuations;
                    vec<JasmineOperand> paramOperands;
                    for (auto [i, param] : enumerate(ast.child(2))) {
                        if (param.kind() == ASTKind::AliasDecl || param.kind() == ASTKind::ConstVarDecl)
                            continue; // Compile-time parameter, just skip it.
                        assert(param.kind() == ASTKind::VarDecl);
                        auto paramType = typeOf(ast.function(), param);
                        if (genCtx.isEmptyType(paramType))
                            continue;
                        const_slice<i8> paramName;
                        array<i8, 64> buffer;
                        if (!param.child(1).missing())
                            paramName = ast.module->str(param.child(1).varInfo(ast.function()).name);
                        else
                            paramName = prints(buffer, i);
                        auto paramOperand = jasmine_add_parameter(func, genCtx.lower(paramType), paramName.data(), paramName.size());
                        if (ast.function()->isCoroutine)
                            paramOperands.push(param.child(1).missing() ? JASMINE_INVALID_OPERAND : paramOperand);
                        else if (!param.child(1).missing())
                            genCtx.setLocal(param.child(1).variable(), paramOperand);
                    }
                    if (ast.function()->captures.size())
                        genCtx.setClosure(jasmine_add_parameter(func, JASMINE_TYPE_PTR, ".closure", 8), genCtx.lower(funType));
                    auto entrypoint = jasmine_add_block(func);
                    jasmine_set_entrypoint(func, entrypoint);
                    jasmine_builder_set_block(builder, entrypoint);
                    if (ast.function()->isCoroutine) {
                        for (auto [i, param] : enumerate(ast.child(2))) {
                            if (param.kind() == ASTKind::AliasDecl || param.kind() == ASTKind::ConstVarDecl)
                                continue; // Compile-time parameter, just skip it.
                            if (!param.child(1).missing())
                                jasmine_append_store_field(builder, genCtx.closureType(), genCtx.closure(), param.child(1).variable() + 2, paramOperands[i]);
                        }
                        JasmineBlock head = jasmine_add_block(func);
                        jasmine_builder_set_block(builder, head);
                        yieldContinuations.push(head);
                        genCtx.callStack.back().coReturn = jasmine_add_block(func);
                        genCtx.callStack.back().coReturnValue = genCtx.temp();
                    }
                    generate(genCtx, builder, ast.child(4), ast.module->voidType());

                    if (ast.function()->isCoroutine) {
                        jasmine_append_store_field(builder, genCtx.closureType(), genCtx.closure(), 0, genCtx.imm(-1));
                        jasmine_append_load_field(builder, genCtx.closureType(), genCtx.callStack.back().coReturnValue, genCtx.closure(), 1);
                        jasmine_append_br(builder, genCtx.addEdgeTo(genCtx.callStack.back().coReturn));
                        jasmine_builder_set_block(builder, genCtx.callStack.back().coReturn);
                        if (expand(funType.returnType()) == Void)
                            jasmine_append_ret_void(builder);
                        else
                            jasmine_append_ret(builder, genCtx.lower(expand(funType.returnType())), genCtx.callStack.back().coReturnValue);
                        jasmine_builder_set_block(builder, entrypoint);
                        auto state = genCtx.temp();
                        jasmine_append_load_field(builder, genCtx.closureType(), state, genCtx.closure(), 0);
                        vec<JasmineEdge> edges;
                        for (JasmineBlock block : yieldContinuations)
                            edges.push(genCtx.addEdge(entrypoint, block));
                        jasmine_append_br_table(builder, genCtx.costateType(), state, edges.data(), edges.size());
                    }
                    genCtx.leave();

                    if (ast.function()->captures.size()) {
                        auto var = genCtx.temp();
                        auto record = genCtx.lower(funType);
                        jasmine_append_var(builder, record, var);
                        if (ast.function()->isCoroutine)
                            jasmine_append_set_field(builder, record, var, 0, genCtx.imm(0));
                        for (const auto& [i, capture] : enumerate(ast.function()->captures)) {
                            u32 addend = ast.function()->isCoroutine ? 2 : 0;
                            const auto& info = ast.function()->locals[capture.index];
                            if (info.expand(module).kind == VariableKind::State)
                                continue;
                            else if (info.expand(module).kind == VariableKind::Capture) {
                                // Our parent captured this variable.
                                auto parent = ast.scope()->parent->function;
                                u32 parentAddend = parent->isCoroutine ? 2 : 0;
                                auto parentRecord = genCtx.lower(parent->type());
                                bool found = false;
                                for (u32 j = 0; j < parent->captures.size(); j ++) if (parent->captures[i].index == info.index) {
                                    if (capture.byRef && parent->captures[i].byRef) {
                                        auto tmp = genCtx.temp();
                                        jasmine_append_load_field(builder, parentRecord, tmp, genCtx.closure(), i + parentAddend);
                                        jasmine_append_set_field(builder, record, var, i + addend, tmp);
                                    } else if (capture.byRef) {
                                        auto tmp = genCtx.temp();
                                        jasmine_append_offset_field(builder, parentRecord, tmp, genCtx.closure(), i + parentAddend);
                                        jasmine_append_set_field(builder, record, var, i + addend, tmp);
                                    } else if (parent->captures[i].byRef) {
                                        auto ptr = genCtx.temp(), tmp = genCtx.temp();
                                        jasmine_append_load_field(builder, parentRecord, ptr, genCtx.closure(), i + parentAddend);
                                        jasmine_append_load(builder, genCtx.lower(parent->captures[i].type), tmp, ptr);
                                        tmp = coerce(genCtx, builder, ast.module->type(ast.function()->captures[i].type), ast.module->type(parent->captures[j].type), tmp);
                                        jasmine_append_set_field(builder, record, var, i + addend, tmp);
                                    } else {
                                        auto tmp = genCtx.temp();
                                        jasmine_append_load_field(builder, parentRecord, tmp, genCtx.closure(), i + parentAddend);
                                        tmp = coerce(genCtx, builder, ast.module->type(ast.function()->captures[i].type), ast.module->type(parent->captures[j].type), tmp);
                                        jasmine_append_set_field(builder, record, var, i + addend, tmp);
                                    }
                                    found = true;
                                }
                                assert(found);
                            } else if (capture.byRef) {
                                auto tmp = genCtx.temp();
                                jasmine_append_addr(builder, JASMINE_TYPE_PTR, tmp, genCtx.local(info.index));
                                jasmine_append_set_field(builder, record, var, i + addend, tmp);
                            } else
                                jasmine_append_set_field(builder, record, var, i + addend, genCtx.local(info.index));
                        }
                        ::store<JasmineOperand>(var, &ast.function()->jasmineClosureVar);
                    }
                }
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::AliasDecl:
            case ASTKind::StructDecl:
            case ASTKind::NamedDecl:
            case ASTKind::UnionDecl:
            case ASTKind::StructCaseDecl:
            case ASTKind::NamedCaseDecl:
            case ASTKind::UnionCaseDecl:
            case ASTKind::GenericNamedDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl:
                return JASMINE_INVALID_OPERAND; // Nothing to be done...yet.

            case ASTKind::If: {
                auto ifTrue = genCtx.addBlock(), continuation = genCtx.addBlock();
                generateConditionalBranch(genCtx, builder, ast.child(0), ifTrue, continuation, false);

                jasmine_builder_set_block(builder, ifTrue);
                generate(genCtx, builder, ast.child(1), genCtx.module->voidType());
                if (!genCtx.isUnreachable)
                    jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), continuation));

                genCtx.isUnreachable = false;
                jasmine_builder_set_block(builder, continuation);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::IfElse:
            case ASTKind::Ternary: {
                auto ifTrue = genCtx.addBlock(), ifFalse = genCtx.addBlock();
                JasmineBlock continuation = JASMINE_INVALID_BLOCK;
                JasmineOperand result;
                Type resultType = typeOf(ast);
                bool hasResult = ast.kind() == ASTKind::Ternary;
                if (hasResult)
                    result = genCtx.temp();
                generateConditionalBranch(genCtx, builder, ast.child(0), ifTrue, ifFalse, false);

                bool leftUnreachable = true, rightUnreachable = true;

                jasmine_builder_set_block(builder, ifTrue);
                auto ifTrueResult = generate(genCtx, builder, ast.child(1), resultType);
                if (hasResult && !genCtx.isUnreachable)
                    jasmine_append_mov(builder, genCtx.lower(resultType), result, ifTrueResult);
                if (!genCtx.isUnreachable) {
                    leftUnreachable = false;
                    if (continuation.index == JASMINE_INVALID_BLOCK.index)
                        continuation = genCtx.addBlock();
                    jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), continuation));
                }

                genCtx.isUnreachable = false;
                jasmine_builder_set_block(builder, ifFalse);
                auto ifFalseResult = generate(genCtx, builder, ast.child(2), resultType);
                if (hasResult && !genCtx.isUnreachable)
                    jasmine_append_mov(builder, genCtx.lower(resultType), result, ifFalseResult);
                if (!genCtx.isUnreachable) {
                    rightUnreachable = false;
                    if (continuation.index == JASMINE_INVALID_BLOCK.index)
                        continuation = genCtx.addBlock();
                    jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), continuation));
                }

                genCtx.isUnreachable = leftUnreachable && rightUnreachable;
                if (genCtx.isUnreachable)
                    return JASMINE_INVALID_OPERAND;
                jasmine_builder_set_block(builder, continuation);
                return coerce(genCtx, builder, destType, resultType, result);
            }

            case ASTKind::While: {
                auto body = genCtx.addBlock(), end = genCtx.addBlock(), continuation = genCtx.addBlock();
                generateConditionalBranch(genCtx, builder, ast.child(0), body, continuation, false);

                genCtx.beginLoop(ast, end, continuation);
                jasmine_builder_set_block(builder, body);
                generate(genCtx, builder, ast.child(1), genCtx.module->voidType());
                if (!genCtx.isUnreachable)
                    jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), end));
                genCtx.endLoop();

                // We put the backwards branch in its own separate block so
                // that continue statements always have a valid target to
                // branch to even though we invert the loop.
                genCtx.isUnreachable = false;
                jasmine_builder_set_block(builder, end);
                generateConditionalBranch(genCtx, builder, ast.child(0), body, continuation, false);

                jasmine_builder_set_block(builder, continuation);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::For: {
                auto body = genCtx.addBlock(), steps = genCtx.addBlock(), continuation = genCtx.addBlock();
                generate(genCtx, builder, ast.child(0), genCtx.module->voidType()); // Initializers.
                generateConditionalBranch(genCtx, builder, ast.child(1), body, continuation, false);

                genCtx.beginLoop(ast, steps, continuation);
                jasmine_builder_set_block(builder, body);
                generate(genCtx, builder, ast.child(2), genCtx.module->voidType());
                if (!genCtx.isUnreachable)
                    jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), steps));
                genCtx.endLoop();

                genCtx.isUnreachable = false;
                jasmine_builder_set_block(builder, steps);
                generate(genCtx, builder, ast.child(3), genCtx.module->voidType());
                generateConditionalBranch(genCtx, builder, ast.child(1), body, continuation, false);

                jasmine_builder_set_block(builder, continuation);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Break: {
                jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), genCtx.currentBreakTarget()));
                genCtx.isUnreachable = true;
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Continue: {
                jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), genCtx.currentContinueTarget()));
                genCtx.isUnreachable = true;
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Multibreak: {
                i64 i = i64(genCtx.loopStack.size()) - 1;
                assert(i >= 0);
                for (u32 j = 0; j < ast.arity() - 1; j ++)
                    i --;
                assert(i >= 0);
                jasmine_append_br(builder, genCtx.addEdge(jasmine_current_block(builder), ast.child(ast.arity() - 1).kind() == ASTKind::Break ? genCtx.loopStack[i].breakTarget : genCtx.loopStack[i].continueTarget));
                genCtx.isUnreachable = true;
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::CoDone: {
                auto type = typeOf(ast, 0);
                assert(type.isFunc() && type.asFunc().isCoroutine());
                value = generate(genCtx, builder, ast.child(0), type);
                auto loweredFunc = genCtx.lower(type);
                if (type.asFunc().isKnownFunction()) {
                    result = genCtx.temp();
                    jasmine_append_get_field(builder, loweredFunc, result, value, 0);
                } else {
                    auto record = genCtx.coroutineType(expand(type.asFunc().returnType()));
                    auto ptr = genCtx.temp();
                    result = genCtx.temp();
                    jasmine_append_get_field(builder, loweredFunc, ptr, value, 1); // Get closure reference.
                    jasmine_append_load_field(builder, record, result, ptr, 0);
                }
                auto check = genCtx.temp();
                jasmine_append_is_lt(builder, genCtx.costateType(), check, result, genCtx.imm(0));
                return coerce(genCtx, builder, destType, typeOf(ast), check);
            }

            case ASTKind::CoNext: {
                auto type = typeOf(ast, 0);
                assert(type.isFunc() && type.asFunc().isCoroutine());
                value = generate(genCtx, builder, ast.child(0), type);
                result = generate(genCtx, builder, ast.child(1), expand(type.asFunc().returnType()));

                if (!genCtx.isSizeZeroType(type.asFunc().returnType())) {
                    if (type.asFunc().isKnownFunction())
                        jasmine_append_set_field(builder, genCtx.lower(type), value, 1, result);
                    else {
                        auto record = genCtx.coroutineType(expand(type.asFunc().returnType()));
                        auto ptr = genCtx.temp();
                        jasmine_append_get_field(builder, genCtx.lower(type), ptr, value, 1); // Get closure reference.
                        jasmine_append_store_field(builder, record, ptr, 1, result);
                    }
                }
                return coerce(genCtx, builder, destType, typeOf(ast), value);
            }

            case ASTKind::CoPeek: {
                auto type = typeOf(ast, 0);
                assert(type.isFunc() && type.asFunc().isCoroutine());
                value = generate(genCtx, builder, ast.child(0), type);
                auto loweredFunc = genCtx.lower(type);
                if (type.asFunc().isKnownFunction()) {
                    result = genCtx.temp();
                    jasmine_append_get_field(builder, loweredFunc, result, value, 1);
                } else {
                    auto record = genCtx.coroutineType(expand(type.asFunc().returnType()));
                    auto ptr = genCtx.temp();
                    result = genCtx.temp();
                    jasmine_append_get_field(builder, loweredFunc, ptr, value, 1); // Get closure reference.
                    jasmine_append_load_field(builder, record, result, ptr, 1);
                }
                return coerce(genCtx, builder, destType, expand(type.asFunc().returnType()), result);
            }

            case ASTKind::Assign: {
                auto src = generate(genCtx, builder, ast.child(1), typeOf(ast, 0));
                if (genCtx.isSizeZeroType(typeOf(ast, 0)))
                    return JASMINE_INVALID_OPERAND;
                if (ast.child(0).kind() == ASTKind::Capture) {
                    auto capture = ast.function()->captures[ast.child(0).variable()];
                    u32 addend = ast.function()->isCoroutine ? 2 : 0;
                    if (capture.byRef) {
                        auto ptr = genCtx.temp();
                        jasmine_append_load_field(builder, genCtx.closureType(), ptr, genCtx.closure(), ast.child(0).variable() + addend);
                        jasmine_append_store(builder, genCtx.lower(typeOf(ast, 0)), ptr, src);
                    } else
                        jasmine_append_store_field(builder, genCtx.closureType(), genCtx.closure(), ast.child(0).variable() + addend, src);
                } else if (isNonStaticVar(ast.child(0)))
                    jasmine_append_mov(builder, genCtx.lower(typeOf(ast, 0)), genCtx.local(ast.child(0).variable()), src);
                else if (ast.child(0).kind() == ASTKind::Global)
                    jasmine_append_store(builder, genCtx.lower(typeOf(ast, 0)), genCtx.global(ast.child(0).variable()), src);
                else
                    unreachable("Assignment during the codegen phase should only operate on local and global variables.");
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::GetField:
            case ASTKind::SetField:
            case ASTKind::AddrField: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));
                switch (ast.kind()) {
                    case ASTKind::GetField:
                        return generateGetField(genCtx, builder, baseType, base, ast.child(1).fieldId(), destType);
                    case ASTKind::AddrField:
                        return generateAddrField(genCtx, builder, baseType, base, ast.child(1).fieldId());
                    case ASTKind::SetField:
                        value = generate(genCtx, builder, ast.child(2), getFieldType(baseType, ast.child(1).fieldId()));
                        generateSetField(genCtx, builder, baseType, base, ast.child(1).fieldId(), value);
                        return JASMINE_INVALID_OPERAND;
                    default:
                        unreachable("Invalid field access kind.");
                }
            }

            case ASTKind::GetFields:
            case ASTKind::AddrFields: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));

                Type resultType = typeOf(ast);
                auto loweredResult = genCtx.lower(resultType);
                auto result = genCtx.temp();
                for (u32 i = 1; i < ast.arity(); i ++) {
                    auto id = ast.child(i).fieldId();
                    if (ast.kind() == ASTKind::GetFields)
                        value = generateGetField(genCtx, builder, baseType, base, id, resultType.asTuple().fieldType(i - 1));
                    else
                        value = generateAddrField(genCtx, builder, baseType, base, id);
                    jasmine_append_set_field(builder, loweredResult, result, i - 1, value);
                }
                return result;
            }

            case ASTKind::SetFields: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));

                AST src = ast.child(ast.arity() - 1);
                Type inputType = typeOf(src);
                auto input = materializeAccessBase(genCtx, builder, inputType, src);

                for (u32 i = 1; i < ast.arity() - 1; i ++) {
                    auto dstId = ast.child(i).fieldId();
                    auto srcId = i - 1;
                    value = generateGetField(genCtx, builder, inputType, input, srcId, inputType.asTuple().fieldType(srcId));
                    generateSetField(genCtx, builder, baseType, base, dstId, value);
                }
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::GetSlice: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));
                maybe<JasmineOperand> low, high;
                if (!ast.child(1).missing())
                    low = some<JasmineOperand>(generate(genCtx, builder, ast.child(1), module->u64Type()));
                if (!ast.child(2).missing())
                    high = some<JasmineOperand>(generate(genCtx, builder, ast.child(2), module->u64Type()));
                return generateGetSlice(genCtx, builder, baseType, base, low, high);
            }

            case ASTKind::SetSlice: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));
                maybe<JasmineOperand> low, high;
                if (!ast.child(1).missing())
                    low = some<JasmineOperand>(generate(genCtx, builder, ast.child(1), module->u64Type()));
                if (!ast.child(2).missing())
                    high = some<JasmineOperand>(generate(genCtx, builder, ast.child(2), module->u64Type()));
                Type sliceType;
                auto dest = generateGetSlice(genCtx, builder, baseType, base, low, high, &sliceType);

                assert(sliceType.isSlice());
                auto loweredSlice = genCtx.lower(sliceType);
                auto loweredElement = genCtx.lower(expand(sliceType.asSlice().elementType()));
                auto src = generate(genCtx, builder, ast.child(3), sliceType);
                auto destPtr = genCtx.temp(), srcPtr = genCtx.temp();
                auto destLength = genCtx.temp(), srcLength = genCtx.temp();
                jasmine_append_get_field(builder, loweredSlice, destLength, dest, 1);
                jasmine_append_get_field(builder, loweredSlice, srcLength, src, 1);

                auto fail = genCtx.addBlock(), continuation = genCtx.addBlock();
                jasmine_append_br_ne(builder, genCtx.sizeType(), destLength, srcLength, genCtx.addEdgeTo(fail), genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, fail);
                jasmine_append_trap(builder);

                jasmine_builder_set_block(builder, continuation);
                auto i = genCtx.temp();
                auto forward = genCtx.addBlock(), backward = genCtx.addBlock(), end = genCtx.addBlock();

                jasmine_append_get_field(builder, loweredSlice, destPtr, dest, 0);
                jasmine_append_get_field(builder, loweredSlice, srcPtr, src, 0);
                jasmine_append_br_lt(builder, JASMINE_TYPE_PTR, destPtr, srcPtr, genCtx.addEdgeTo(backward), genCtx.addEdgeTo(forward));

                jasmine_builder_set_block(builder, backward);
                auto backwardLoop = genCtx.addBlock();
                jasmine_append_mov(builder, genCtx.sizeType(), i, genCtx.imm(0));
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, destLength, genCtx.addEdgeTo(end), genCtx.addEdgeTo(backwardLoop));

                jasmine_builder_set_block(builder, backwardLoop);
                auto tmp = genCtx.temp();
                jasmine_append_load_index(builder, loweredElement, tmp, srcPtr, genCtx.sizeType(), i);
                jasmine_append_store_index(builder, loweredElement, destPtr, genCtx.sizeType(), i, tmp);
                jasmine_append_add(builder, genCtx.sizeType(), i, i, genCtx.imm(1));
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, destLength, genCtx.addEdgeTo(end), genCtx.addEdgeTo(backwardLoop));

                jasmine_builder_set_block(builder, forward);
                auto forwardLoop = genCtx.addBlock();
                jasmine_append_sub(builder, genCtx.sizeType(), i, destLength, genCtx.imm(1));
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, destLength, genCtx.addEdgeTo(end), genCtx.addEdgeTo(forwardLoop));

                jasmine_builder_set_block(builder, forwardLoop);
                jasmine_append_load_index(builder, loweredElement, tmp, srcPtr, genCtx.sizeType(), i);
                jasmine_append_store_index(builder, loweredElement, destPtr, genCtx.sizeType(), i, tmp);
                jasmine_append_sub(builder, genCtx.sizeType(), i, i, genCtx.imm(1));
                jasmine_append_br_ge(builder, genCtx.sizeType(), i, destLength, genCtx.addEdgeTo(end), genCtx.addEdgeTo(forwardLoop));

                jasmine_builder_set_block(builder, end);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Length: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));
                return coerce(genCtx, builder, destType, typeOf(ast), generateLength(genCtx, builder, baseType, base, typeOf(ast)));
            }

            case ASTKind::SizeOf: {
                Type type = evaluateType(module, ast.function(), ast.child(0));
                return coerce(genCtx, builder, destType, typeOf(ast), jasmine_sizeof(genCtx.callStack.back().output, genCtx.lower(type)));
            }

            case ASTKind::GetIndex:
            case ASTKind::SetIndex:
            case ASTKind::AddrIndex: {
                Type baseType = typeOf(ast, 0);
                auto base = materializeAccessBase(genCtx, builder, baseType, ast.child(0));
                auto index = generate(genCtx, builder, ast.child(1), ast.module->u64Type());
                switch (ast.kind()) {
                    case ASTKind::GetIndex:
                        return generateGetIndex(genCtx, builder, baseType, base, index, destType);
                    case ASTKind::AddrIndex:
                        return generateAddrIndex(genCtx, builder, baseType, base, index);
                    case ASTKind::SetIndex:
                        generateSetIndex(genCtx, builder, baseType, base, index, ast.child(2));
                        return JASMINE_INVALID_OPERAND;
                    default:
                        unreachable("Invalid field access kind.");
                }
            }

            case ASTKind::Deref: {
                auto ptrType = typeOf(ast, 0);
                auto resultType = ptrType.asPtr().elementType();
                if (genCtx.isSizeZeroType(resultType))
                    return JASMINE_INVALID_OPERAND;
                auto src = generate(genCtx, builder, ast.child(0), ptrType);
                auto dest = genCtx.temp();
                jasmine_append_load(builder, genCtx.lower(resultType), dest, src);
                return coerce(genCtx, builder, destType, resultType, dest);
            }

            case ASTKind::AddressOf: {
                auto resultType = expand(typeOf(ast).asPtr().elementType());
                auto dest = genCtx.temp();
                auto base = ast.child(0);
                if (base.kind() == ASTKind::Bind) {
                    generate(genCtx, builder, base, resultType);
                    base = base.child(0);
                }
                if (genCtx.isEmptyType(typeOf(ast, 0)))
                    return genCtx.emptyRef(typeOf(ast, 0));
                if (isNonStaticVar(base))
                    jasmine_append_addr(builder, JASMINE_TYPE_PTR, dest, genCtx.local(base.variable()));
                else if (base.kind() == ASTKind::Capture) {
                    if (ast.function()->captures[base.variable()].byRef)
                        jasmine_append_load_field(builder, genCtx.lower(ast.function()->type()), dest, genCtx.closure(), base.variable() + (ast.function()->isCoroutine ? 2 : 0));
                    else
                        jasmine_append_offset_field(builder, genCtx.lower(ast.function()->type()), dest, genCtx.closure(), base.variable() + (ast.function()->isCoroutine ? 2 : 0));
                } else if (base.kind() == ASTKind::Global)
                    jasmine_append_mov(builder, JASMINE_TYPE_PTR, dest, genCtx.global(base.variable()));
                else
                    unreachable("Expected local or global variable in address-of expression ", ast);
                return dest;
            }

            case ASTKind::Store: {
                auto ptrType = expand(typeOf(ast, 0));
                auto resultType = expand(ptrType.asPtr().elementType());
                auto dest = generate(genCtx, builder, ast.child(0), ptrType);
                auto src = generate(genCtx, builder, ast.child(1), typeOf(ast, 1));
                jasmine_append_store(builder, genCtx.lower(resultType), dest, src);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Then:
                generate(genCtx, builder, ast.child(0), destType);
                generate(genCtx, builder, ast.child(1), destType);
                return JASMINE_INVALID_OPERAND;

            case ASTKind::Match:
                generateMatch(genCtx, builder, ast);
                return JASMINE_INVALID_OPERAND;

            case ASTKind::Is: {
                Type inputType = typeOf(ast, 0);
                auto input = generate(genCtx, builder, ast.child(0), inputType);
                auto result = genCtx.temp();

                auto ifFalse = genCtx.addBlock(), continuation = genCtx.addBlock();
                generatePattern(genCtx, builder, ast.child(1), inputType, input, ifFalse);
                jasmine_append_mov(builder, JASMINE_TYPE_BOOL, result, genCtx.imm(1));
                jasmine_append_br(builder, genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, ifFalse);
                jasmine_append_mov(builder, JASMINE_TYPE_BOOL, result, genCtx.imm(0));
                jasmine_append_br(builder, genCtx.addEdgeTo(continuation));

                jasmine_builder_set_block(builder, continuation);
                return coerce(genCtx, builder, destType, module->boolType(), result);
            }

            case ASTKind::TypeField:
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::GenericInst: {
                Type type = expand(evaluateType(module, genCtx.func(), ast));
                if (isAtom(type)) {
                    auto impl = genCtx.atomRef(type);
                    if (destType.isPtr())
                        return impl; // It's a static/data ref, so natively a pointer.
                    auto val = genCtx.temp();
                    jasmine_append_load(builder, genCtx.lower(type), val, impl);
                    return coerce(genCtx, builder, destType, type, val);
                }
                unreachable("Non-atom typenames are not permitted in value position.");
            }

            case ASTKind::Namespace: {
                generate(genCtx, builder, ast.child(1), destType);
                return JASMINE_INVALID_OPERAND;
            }

            case ASTKind::Do:
            case ASTKind::TopLevel: {
                JasmineOperand result;
                for (AST child : ast)
                    result = generate(genCtx, builder, child, destType);
                if (destType != Void)
                    return result;
                return JASMINE_INVALID_OPERAND;
            }
            default:
                unreachable("Could not lower AST node '", ast, "' to Jasmine IR.");
        }
    }

    struct AssemblyArtifact : public ArtifactData {
        JasmineAssembly assembly;
        Module* ast;
        AssemblyArtifact(Artifact* artifact, JasmineAssembly assembly_in, Module* ast_in):
            ArtifactData(artifact), assembly(assembly_in), ast(ast_in) {}

        ~AssemblyArtifact() {
            if (assembly.handle)
                jasmine_destroy_assembly(assembly);
            delete ast;
        }

        maybe<const_slice<i8>> getSource() override {
            return none<const_slice<i8>>();
        }

        maybe<const_slice<u32>> getLineOffsets() override {
            return none<const_slice<u32>>();
        }

        void print(Compilation* compilation) override {
            println("<binary object>");
        }

        u64 reportSize() override {
            // TODO: Report something meaningful here.
            return 0;
        }
    };

    void mangleNamesInNamespace(Module* module, Namespace* ns) {
        for (Scope* scope : ns->constituentScopes) if (scope->isGlobal()) {
            println("    - Visiting scope ", hex(scope));
            vec<i8> prefix;
            auto vr = vec_ref(prefix);
            Scope* iter = scope;
            vec<Namespace*> parentNamespaces;
            while (iter && iter->hasNamespaceParent) {
                if (iter->kind == Scope::Kind::Namespace)
                    parentNamespaces.push(iter->module->namespaces[iter->ns]);
                iter = iter->parent;
            }
            for (i64 i = i64(parentNamespaces.size()) - 1; i >= 0; i --)
                vr = format(vr, module->str(parentNamespaces[i]->name()), '.');
            println("       - Prefix is ", prefix);

            for (const auto& [k, v] : scope->entries) if (scope->module->globals[v].kind == VariableKind::Variable) {
                scope->module->globals[v].name = module->sym(tostring(prefix, module->str(k)));
                println("       - Adapting global with basename ", module->str(k), " (", v, ") to ", module->str(scope->module->globals[v].name));
            }
        }
        for (Namespace* parent : ns->parents) if (parent->node == ns->node)
            mangleNamesInNamespace(module, parent);
    }

    NOINLINE Artifact* generateJasmine(Artifact* artifact, u32 optimizationLevel) {
        assert(artifact->kind == ArtifactKind::FinalizedAST);

        Module* module = artifact->as<Module>();
        auto artifactName = module->str(artifact->name);
        JasmineModule output = jasmine_create_module_with_symbol_table(artifactName.data(), artifactName.size(), &artifact->parent->compilation->symbols);

        for (auto i : indices(module->globals)) {
            if (module->globals[i].kind == VariableKind::Variable && module->globalParentNamespaces[i]) {
                auto node = module->globalParentNamespaces[i];
                vec<NamespaceTree*> parentNodes;
                while (node) {
                    parentNodes.push(node);
                    node = node->parent;
                }
                vec<i8> mangled;
                auto vr = vec_ref(mangled);
                for (i64 i = i64(parentNodes.size()) - 1; i >= 0; i --)
                    vr = format(vr, module->str(parentNodes[i]->name), '.');
                vr = format(vr, module->str(module->globals[i].name));
                module->globals[i].name = module->sym(mangled);
            }
        }

        auto& topLevels = module->compilation->topLevels;
        i8 buffer[64];
        slice<i8> name = prints({ buffer, 64 }, "<toplevel", topLevels ++, ">");
        artifact->topLevel = module->sym(name);

        JasmineFunction topLevel = jasmine_create_function(output, name.data(), name.size(), JASMINE_TYPE_VOID, JASMINE_FUNCTION_FLAGS_NONE);
        JasmineBlock topLevelEntrypoint = jasmine_add_block(topLevel);
        jasmine_set_entrypoint(topLevel, topLevelEntrypoint);

        JasmineBuilder builder = jasmine_create_builder(output);
        GenerationContext genCtx(builder, module, output);
        if (optimizationLevel < 2)
            genCtx.setAssembly(jasmine_create_assembly(output));
        genCtx.enter(nullptr, topLevel);
        jasmine_builder_set_block(builder, topLevelEntrypoint);
        auto result = generate(genCtx, builder, module->getTopLevel(), module->getTopLevel().type());
        jasmine_append_ret_void(builder);
        genCtx.leave();

        for (Function* function : module->instantiationsToGenerate) {
            auto node = function->module->node(function->decl);
            if (!node.scope()->parent->function)
                generate(genCtx, builder, node, module->voidType());
        }

        if (optimizationLevel < 2) {
            jasmine_compile_module_only(*genCtx.assembly, output, optimizationLevel, true);
            artifact->update(new AssemblyArtifact(artifact, *genCtx.assembly, module));
            return artifact;
        }
        artifact->update(new JasmineArtifact(artifact, output, module));
        return artifact;
    }

    NOINLINE Artifact* emitAssembly(Artifact* artifact, u32 optimizationLevel) {
        assert(artifact->kind == ArtifactKind::JasmineIR);

        JasmineArtifact* jasmineIR = artifact->as<JasmineArtifact>();
        JasmineModule module = jasmineIR->module;
        JasmineAssembly assembly = jasmine_create_assembly(module);
        jasmine_compile(assembly, module, optimizationLevel, true);

        artifact->update(new AssemblyArtifact(artifact, assembly, jasmineIR->ast));
        return artifact;
    }

    void writeELF(Artifact* artifact, const_slice<i8> path) {
        assert(artifact->kind == ArtifactKind::Assembly);

        JasmineAssembly assembly = artifact->as<AssemblyArtifact>()->assembly;
        jasmine_write_relocatable_elf_object(assembly, path.data(), path.size());
    }

    JasmineAssembly takeAssembly(Artifact* artifact) {
        auto as = artifact->as<AssemblyArtifact>()->assembly;
        artifact->as<AssemblyArtifact>()->assembly.handle = nullptr;
        return as;
    }

    JasmineAssembly createEntrypoint(Compilation* compilation) {
        compilation->ensureTopologicalOrder();

        Assembly* as = new Assembly(compilation->symbols);
        #ifdef RT_AMD64
            #ifdef RT_LINUX
                using ASM = AMD64LinuxAssembler;

                #ifdef RT_ASAN
                    ASM::global(*as, Label::fromSym(as->symtab["main"])); // Total hack but we need to play nice with C to use ASAN I think.
                #else
                    ASM::global(*as, Label::fromSym(as->symtab["_start"]));
                #endif
                ASM::pop64(*as, GP(ASM::RDI));
                ASM::mov64(*as, GP(ASM::RSI), GP(ASM::RSP));
                ASM::lai64(*as, GP(ASM::RDX), Mem(ASM::RSP, 8), GP(ASM::RDI));
                ASM::and64(*as, GP(ASM::RSP), GP(ASM::RSP), Imm(-16));
                ASM::sub64(*as, GP(ASM::RSP), GP(ASM::RSP), Imm(8));
                ASM::push64(*as, GP(ASM::RDI));
                ASM::push64(*as, GP(ASM::RSI));
                ASM::push64(*as, GP(ASM::RDX));
                ASM::call(*as, Func(as->symtab["clrt.init"]));
                ASM::pop64(*as, GP(ASM::RDI));
                ASM::pop64(*as, GP(ASM::RSI));
                ASM::pop64(*as, GP(ASM::RDX));
                ASM::add64(*as, GP(ASM::RSP), GP(ASM::RSP), Imm(8));
                for (Artifact* artifact : compilation->topologicalOrder)
                    ASM::call(*as, Func(as->symtab[compilation->str(artifact->topLevel)]));
                ASM::call(*as, Func(as->symtab["clrt.deinit"]));
            #endif
        #else
            #error "No assembler found for current platform."
        #endif
        return JasmineAssembly { .handle = as };
    }

    JasmineExecutable load(Artifact* artifact) {
        assert(artifact->kind == ArtifactKind::Assembly);

        JITRuntimeShims* shims = artifact->parent->compilation->ensureJITRuntimeShims();

        AssemblyArtifact* assemblyArtifact = artifact->as<AssemblyArtifact>();
        JasmineAssembly assemblies[2];
        assemblies[0] = assemblyArtifact->assembly;
        assemblies[1] = JasmineAssembly { .handle = shims->assembly };
        JasmineExecutable executable = jasmine_link_assemblies(assemblies, 2);
        jasmine_load_executable(executable);
        return executable;
    }
}