#ifndef CLOVER_AST_H
#define CLOVER_AST_H

#include "clover/limits.h"
#include "rt/def.h"
#include "util/hash.h"
#include "util/sym.h"
#include "util/vec.h"
#include "clover/compilation.h"
#include "clover/type.h"
#include "clover/lex.h"
#include "clover/scope.h"
#include "clover/value.h"
#include "clover/analyze.h"
#include "clover/error.h"

namespace clover {
    #define FOR_EACH_AST_KIND(macro) \
        /* (uppercase, lowercase, symbol, isLeaf, arity) */ \
        \
        /* Terminals */ \
        macro(Local, local, _, true, 0) \
        macro(Capture, capture, _, true, 0) \
        macro(Const, const, _, true, 0) \
        macro(Typename, typename, _, true, 0) \
        macro(Global, global, _, true, 0) \
        macro(GlobalConst, globalConst, _, true, 0) \
        macro(GlobalTypename, globalTypename, _, true, 0) \
        macro(Ident, ident, _, true, 0) \
        macro(Literal, literal, _, true, 0) \
        macro(Field, field, _, true, 0) \
        macro(Uninit, uninit, _, true, 0) \
        macro(Int, int, _, true, 0) \
        macro(Unsigned, unsigned, _, true, 0) \
        macro(Float, float, _, true, 0) \
        macro(String, string, _, true, 0) \
        macro(Bool, bool, _, true, 0) \
        macro(Char, char, _, true, 0) \
        macro(AnyType, anyType, any, true, 0) \
        macro(Hole, hole, hole, true, 0) \
        macro(Wildcard, wildcard, wildcard, true, 0) /* Used in paths to indicate a glob. */ \
        macro(ResolvedFunction, resolvedFunction, resolved_function, true, 0) /* Encodes function index in symbol. */ \
        macro(ResolvedOverloads, resolvedOverloads, resolved_overloads, true, 0) /* Encodes overloads index in symbol. */ \
        macro(ResolvedGenericType, resolvedGenericType, _, true, 0) /* Encodes generic type index in symbol. */ \
        macro(ResolvedNamespace, resolvedNamespace, resolved_namespace, true, 0) /* Encodes namespace index in symbol. */ \
        macro(Error, error, error, true, 0) /* Used to mark where an error was reported. */ \
        macro(Missing, missing, missing, true, 0) /* Used to mark missing expressions in nodes where some children are optional. */ \
        \
        /* Expressions */ \
        macro(Paren, paren, paren, false, 1) \
        macro(Add, add, +, false, 2) \
        macro(Sub, sub, -, false, 2) \
        macro(Mul, mul, *, false, 2) \
        macro(Div, div, /, false, 2) \
        macro(Rem, rem, %, false, 2) \
        macro(Exp, exp, **, false, 2) \
        macro(BitAnd, bitAnd, &, false, 2) \
        macro(BitOr, bitOr, |, false, 2) \
        macro(BitXor, bitXor, ^, false, 2) \
        macro(BitShl, bitShl, <<, false, 2) \
        macro(BitShr, bitShr, >>, false, 2) \
        macro(BitRol, bitRol, /<, false, 2) \
        macro(BitRor, bitRor, />, false, 2) \
        macro(And, and, and, false, 2) \
        macro(Or, or, or, false, 2) \
        macro(AddEq, addEq, +=, false, 2) \
        macro(SubEq, subEq, -=, false, 2) \
        macro(MulEq, mulEq, *=, false, 2) \
        macro(DivEq, divEq, /=, false, 2) \
        macro(RemEq, remEq, %=, false, 2) \
        macro(ExpEq, ExpEq, **=, false, 2) \
        macro(BitAndEq, bitAndEq, &=, false, 2) \
        macro(BitOrEq, bitOrEq, |=, false, 2) \
        macro(BitXorEq, bitXorEq, ^=, false, 2) \
        macro(BitShlEq, bitShlEq, <<=, false, 2) \
        macro(BitShrEq, bitShrEq, >>=, false, 2) \
        macro(BitRolEq, bitRolEq, /<=, false, 2) \
        macro(BitRorEq, bitRorEq, />=, false, 2) \
        macro(BitNot, bitNot, ~, false, 1) \
        macro(Not, not, not, false, 1) \
        macro(Less, less, <, false, 2) \
        macro(LessEq, lessEq, <=, false, 2) \
        macro(Greater, greater, >, false, 2) \
        macro(GreaterEq, greaterEq, >=, false, 2) \
        macro(Equal, equal, ==, false, 2) \
        macro(NotEqual, notEqual, !=, false, 2) \
        macro(Plus, plus, plus, false, 1) \
        macro(Minus, minus, minus, false, 1) \
        macro(Deref, deref, deref, false, 1) \
        macro(AddressOf, addressOf, address_of, false, 1) \
        macro(Assign, assign, =, false, 2) \
        macro(Store, store, store, false, 2) \
        macro(PreIncr, preIncr, pre_incr, false, 1) \
        macro(PreDecr, preDecr, pre_decr, false, 1) \
        macro(PostIncr, postIncr, post_incr, false, 1) \
        macro(PostDecr, postDecr, post_decr, false, 1) \
        macro(Length, length, length, false, 1) \
        macro(SizeOf, sizeOf, size_of, false, 1) \
        macro(Is, is, is, false, 2) \
        macro(In, in, in, false, 2) \
        macro(NamedParameter, namedParameter, named_parameter, false, 2) \
        macro(Stars, stars, stars, false, -1) /* Horrible syntax hack. It's lhs, rhs, then any number of 1s or 2s encoded as integers. */ \
        macro(New, new, new, false, 1) \
        macro(NewArray, newArray, new_array, false, 1) \
        macro(Del, del, del, false, 1) \
        macro(DelExpr, delExpr, del_expr, false, -1) /* Returns its first operand, but additionally deletes a variadic number of additional variables. */ \
        macro(EnsureFunction, ensureFunction, ensure_function, false, 1) /* Used when taking the value of a resolved function outside of a call. */ \
        \
        /* Aggregates */ \
        macro(Call, call, call, false, -1) \
        macro(Construct, construct, construct, false, -1) \
        macro(CallMethod, callMethod, call_method, false, -1) \
        macro(GetIndex, getIndex, get_index, false, 2) \
        macro(AddrIndex, addrIndex, addr_index, false, 2) \
        macro(EnsureAddrIndex, ensureAddrIndex, ensure_addr_index, false, 2) \
        macro(SetIndex, setIndex, set_index, false, 3) \
        macro(GetIndices, getIndices, get_indices, false, -1) \
        macro(AddrIndices, addrIndices, addr_indices, false, -1) \
        macro(EnsureAddrIndices, ensureAddrIndices, ensure_addr_indices, false, -1) \
        macro(SetIndices, setIndices, set_indices, false, -1) \
        macro(GetField, getField, get_field, false, 2) \
        macro(AddrField, addrField, addr_field, false, 2) \
        macro(EnsureAddrField, ensureAddrField, ensure_addr_field, false, 2) \
        macro(SetField, setField, set_field, false, 3) \
        macro(GetFields, getFields, get_fields, false, -1) \
        macro(AddrFields, addrFields, addr_fields, false, -1) \
        macro(EnsureAddrFields, ensureAddrFields, ensure_addr_fields, false, -1) \
        macro(SetFields, setFields, set_fields, false, -1) \
        macro(GetSlice, getSlice, get_slice, false, 3) \
        macro(SetSlice, setSlice, set_slice, false, 4) \
        macro(List, list, list, false, -1) \
        macro(Tuple, tuple, tuple, false, -1) \
        macro(Splat, splat, ..., false, 1) \
        \
        /* Type nodes */ \
        macro(ArrayType, arrayType, array_type, false, 2) \
        macro(SliceType, sliceType, slice_type, false, 1) \
        macro(PtrType, ptrType, ptr_type, false, 1) \
        macro(OwnType, ownType, own_type, false, 1) \
        macro(UninitType, uninitType, uninit_type, false, 1) \
        macro(GenericInst, genericInst, inst, false, -1) \
        macro(TupleType, tupleType, tuple_type, false, -1) \
        macro(FunType, funType, fun_type, false, -1) \
        macro(TypeField, typeField, type_field, false, 2) \
        macro(Projection, projection, projection, false, 2) /* GenericType Name */ \
        \
        /* Declarations */ \
        macro(VarDecl, varDecl, var, false, 3) /* Type? Name Init? */ \
        macro(FunDecl, funDecl, fun, false, 5) /* Type? Name ArgsTuple Raises? Body */ \
        macro(CoroutineDecl, coroutineDecl, cofun, false, 5) /* Just used to mark that a FunDecl is a coroutine between parsing and scope resolution. */ \
        macro(Lambda, lambda, lambda, false, 2) /* Interstitial construct that expands to a Do during scope resolution. */ \
        macro(GenericFunDecl, genericFunDecl, generic_fun, false, 5) /* Type? Link? ArgsTuple Raises? Body */ \
        macro(ConstVarDecl, constVarDecl, const_var, false, 2) \
        macro(ConstFunDecl, constFunDecl, const_fun, false, 3) \
        macro(AliasDecl, aliasDecl, alias, false, 3) /* Name Parameters? Type? */ \
        macro(NamedDecl, namedDecl, named, false, 3) /* Name Parameters? Type? */ \
        macro(StructDecl, structDecl, struct, false, -1) /* Name Parameters? Fields? */ \
        macro(UnionDecl, unionDecl, union, false, -1) /* Name Parameters? Cases? */ \
        macro(NamedCaseDecl, namedCaseDecl, named_case, false, 3) /* Name ParentIndex? Cases? */ \
        macro(StructCaseDecl, structCaseDecl, struct_case, false, -1) /* Name ParentIndex? Cases? */ \
        macro(UnionCaseDecl, unionCaseDecl, union_case, false, -1) /* Name ParentIndex? Cases? */ \
        macro(KindDecl, kindDecl, kind, false, -1) \
        macro(GenericStructDecl, genericStructDecl, generic_struct_decl, false, -1) \
        macro(GenericUnionDecl, genericUnionDecl, generic_union_decl, false, -1) \
        macro(GenericNamedDecl, genericNamedDecl, generic_named_decl, false, -1) \
        macro(GenericAliasDecl, genericAliasDecl, generic_alias_decl, false, -1) \
        macro(Namespace, namespace, namespace, false, 2) /* Name Body */ \
        macro(UseModule, useModule, use_module, false, 1) \
        macro(UseLocal, useLocal, use_local, false, 1) \
        macro(As, as, as, false, 2) \
        macro(Export, export, export, false, 1) \
        macro(Bind, bind, bind, false, 2) /* Name Value */ \
        \
        /* Control */ \
        macro(Do, do, do, false, -1) \
        macro(DoScoped, doScoped, do_scoped, false, -1) \
        macro(If, if, if, false, 2) \
        macro(IfElse, ifElse, if_else, false, 3) \
        macro(Ternary, ternary, ternary, false, 3) \
        macro(While, while, while, false, 2) \
        macro(For, for, for, false, -1) /* BindingGroup+ Body initially, transformed later into Setup Condition Body Step */ \
        macro(ForExpr, forExpr, for_expr, false, -1) /* Same as `for` but in an expression position. */ \
        macro(SplatForExpr, splatForExpr, splat_for_expr, false, -1) /* Fused version of ForExpr with a trailing splat operator. */ \
        macro(IteratorBinding, iteratorBinding, iterator_binding, false, 4) /* Pattern Iterable BreakIf? ContinueUnless? */ \
        macro(RangeIncrBinding, rangeIncrBinding, range_incr_binding, false, 7) /* Low Pattern High LowInclusive HighInclusive BreakIf? ContinueUnless? */ \
        macro(RangeDecrBinding, rangeDecrBinding, range_decr_binding, false, 7) /* High Pattern Low HighInclusive LowInclusive BreakIf? ContinueUnless? */ \
        macro(Then, then, then, false, 2) \
        macro(Break, break, break, false, 0) \
        macro(Continue, continue, continue, false, 0) \
        macro(Multibreak, multibreak, multibreak, false, -1) \
        macro(Return, return, return, false, 1) \
        macro(Yield, yield, yield, false, 1) \
        macro(CoNext, coNext, co_next, false, 2) \
        macro(CoPeek, coPeek, co_peek, false, 1) \
        macro(CoDone, coDone, co_done, false, 1) \
        macro(Raise, raise, raise, false, 1) \
        macro(On, on, on, false, 2) \
        macro(Case, case, case, false, 2) \
        macro(Match, match, match, false, -1) \
        macro(TopLevel, toplevel, toplevel, false, -1)

    struct Arity {
        u32 variadic : 1;
        u32 arityIfNotVariadic : 31;

        bool isVariadic() const {
            return variadic;
        }

        u32 arity() const {
            assert(!isVariadic());
            return arityIfNotVariadic;
        }

        static Arity Variadic() {
            return { .variadic = true, .arityIfNotVariadic = 0 };
        }

        static Arity Of(u32 arity) {
            return { .variadic = false, .arityIfNotVariadic = arity };
        }
    };

    struct ASTWord {
        #define DEFINE_ENUM(upper, ...) upper,
        enum Kind : u32 {
            FOR_EACH_AST_KIND(DEFINE_ENUM)
            NumKinds,
            LastLocal = Typename,
            LastGlobal = GlobalTypename,
            LastTerminal = Missing,
            Ref = 255
        };
        #undef DEFINE_ENUM

        constexpr static u32 KindBits = 8;
        constexpr static u32 MaxKinds = (1 << KindBits) - 1;
        static_assert(NumKinds < MaxKinds);

        constexpr static u32 MetaBits = 0;
        constexpr static u32 PayloadBits = 32 - KindBits;
        constexpr static u32 ConstantBits = PayloadBits - 1; // 1 bit to store whether it's inline or not.
        constexpr static u32 ArityBits = 24; // At least 24 bits to store arity.
        constexpr static u32 IndexBits = PayloadBits; // We could probably shuffle things around to widen this a bit. But 2^24 nodes per module seems approximately reasonable.

        static_assert(1 << PayloadBits >= Limits::SymbolsPerCompilation);
        static_assert(1 << PayloadBits >= Limits::IdsPerCompilation);
        static_assert(1 << ConstantBits >= Limits::ConstantsPerFunction);
        static_assert(1 << ArityBits >= Limits::MaxChildrenPerNode);

        union {
            struct { u32 ref : KindBits; NodeIndex child : PayloadBits; };
            struct { Kind kind : KindBits; u32 symbol : PayloadBits; };
            struct { Kind : KindBits; UniqueId id : PayloadBits; };
            struct { Kind : KindBits; u32 constantIndex : ConstantBits; u32 isInline : 1; };
            struct { Kind : KindBits; i32 inlineSigned : ConstantBits; u32 : 1; };
            struct { Kind : KindBits; u32 inlineUnsigned : ConstantBits; u32 : 1; };
            struct { Kind : KindBits; u32 arity : ArityBits; };
            u32 bits;
        };

        inline ASTWord() = default;

        inline static ASTWord fromBits(u32 bits) {
            ASTWord word;
            word.bits = bits;
            return word;
        }

        inline constexpr static bool isLeaf(Kind kind) {
            return u8(kind) <= u8(LastTerminal);
        }

        inline bool isLeaf() const {
            return isLeaf(kind);
        }

        inline bool isRef() const {
            return kind == Kind::Ref;
        }

        inline void makeRef(u32 node) {
            kind = Kind::Ref;
            child = node;
        }

        inline static ASTWord makeRefOf(u32 node) {
            ASTWord word;
            word.makeRef(node);
            return word;
        }
    };

    using ASTKind = ASTWord::Kind;

    extern const i8* AST_NAMES_UPPER[ASTKind::NumKinds];
    extern const i8* AST_NAMES_LOWER[ASTKind::NumKinds];
    extern const i8* AST_NAMES_SYMBOLIC[ASTKind::NumKinds];

    struct VariableInfo;
    struct Function;
    struct Namespace;
    struct GenericType;
    struct IndexedAST;

    template<typename A, typename B>
    struct IndexPair;

    struct AST {
        static constexpr u32 HeaderSlots = 1;
        static constexpr u32 HeaderSlot = 0;

        Module* module;
        NodeIndex node;
        ASTWord word;

        inline AST():
            module(nullptr), node(0) {}

        inline AST(Module* module_in, NodeIndex node_in, u32 word_in):
            module(module_in), node(node_in), word(ASTWord::fromBits(word_in)) {}

        inline AST(Module* module_in, ASTWord inlineWord):
            module(module_in), node(InvalidNode), word(inlineWord) {}

        inline ASTWord& firstWord();
        inline ASTWord firstWord() const;
        inline ASTWord& nthWord(u32 i);
        inline ASTWord nthWord(u32 i) const;
        inline ASTWord& refWord(u32 i);
        inline ASTWord refWord(u32 i) const;
        inline ASTWord asOperand() const;
        inline ASTKind kind() const;
        inline void setKind(ASTKind kind);
        inline u32 arity() const;
        inline void setArity(u32 newArity);
        inline i64 intConst() const;
        inline u64 uintConst() const;
        inline u32 fieldId() const;
        inline u32 constId() const;
        inline Function* resolvedFunction() const;
        inline Overloads* resolvedOverloads() const;
        inline Namespace* resolvedNamespace() const;
        inline GenericType* genericType() const;
        inline f64 floatConst() const;
        inline Symbol stringConst() const;
        inline bool boolConst() const;
        inline u32 charConst() const;
        inline void removeChild(u32 i);
        inline void trimChildrenTo(u32 newArity);
        inline void setIntConst(i64 i);
        inline void setUintConst(u64 i);
        inline void setFieldId(u32 i);
        inline void setConstId(u32 i);
        inline void setResolvedFunction(Function* function);
        inline void setResolvedOverloads(Overloads* overloads);
        inline void setResolvedNamespace(Namespace* ns);
        inline void setGenericType(GenericType* genericType);
        inline void setFloatConst(f64 f);
        inline void setStringConst(Symbol s);
        inline void setBoolConst(bool b);
        inline void setCharConst(u32 c);
        inline Symbol symbol() const;
        inline void setSymbol(Symbol s);
        inline u32 variable() const;
        inline bool isLocal() const;
        inline bool isGlobal() const;
        inline bool isVariable() const;
        inline bool missing() const;
        inline const VariableInfo& varInfo() const;
        inline VariableInfo& varInfo();
        inline const VariableInfo& varInfo(Function* function) const;
        inline VariableInfo& varInfo(Function* function);
        inline Function* function() const;
        inline void setVariable(u32 var);
        inline AST child(u32 i) const;
        inline IndexedAST indexedChild(u32 i) const;
        inline void setChild(u32 i, AST node);
        inline Type type() const;
        inline Type type(Module* module) const;
        inline Type type(Function* function) const;
        inline TypeIndex typeIndex() const;
        inline TypeIndex typeIndex(Module* module) const;
        inline TypeIndex typeIndex(Function* function) const;
        inline IndexPair<u32, u32> origin() const;
        inline IndexPair<u32, u32> childOrigin(u32 i) const;

        inline explicit operator bool() const {
            return module;
        }

        template<TypeKind K>
        inline HandleType<K> type() const {
            return this->type().as<K>();
        }

        template<TypeKind K>
        inline HandleType<K> type(Module* module) const {
            return this->type(module).as<K>();
        }

        template<TypeKind K>
        inline HandleType<K> type(Function* function) const {
            return this->type(function).as<K>();
        }

        inline void setType(TypeIndex t);
        inline void setType(Type t);
        inline Scope* scope() const;
        inline void setScope(Scope* scope);

        inline bool isLeaf() const {
            return firstWord().isLeaf();
        }

        inline bool isRef() const {
            return firstWord().isRef();
        }

        struct Iterator {
            Module* module;
            u32 word;

            inline Iterator(Module* module_in, u32 word_in):
                module(module_in), word(word_in) {}

            inline AST operator*() const;

            inline bool operator==(const Iterator& other) const {
                return module == other.module && word == other.word;
            }

            inline bool operator!=(const Iterator& other) const {
                return module != other.module || word != other.word;
            }

            inline Iterator& operator++() {
                word ++;
                return *this;
            }

            inline Iterator operator++(i32) {
                Iterator i = *this;
                word ++;
                return i;
            }
        };

        Iterator begin() const {
            if (firstWord().isLeaf())
                return Iterator(module, word.bits);
            else
                return Iterator(module, word.bits + HeaderSlots);
        }

        Iterator end() const {
            if (firstWord().isLeaf())
                return Iterator(module, word.bits);
            else
                return Iterator(module, word.bits + HeaderSlots + arity());
        }

        Span<Iterator> children(u32 startIndex) const {
            assert(!firstWord().isLeaf());
            assert(startIndex <= arity());
            return { Iterator(module, word.bits + HeaderSlots + startIndex), end() };
        }

        Span<Iterator> children(u32 startIndex, u32 endIndex) const {
            assert(!firstWord().isLeaf());
            assert(endIndex <= arity());
            assert(startIndex <= endIndex);
            return { Iterator(module, word.bits + HeaderSlots + startIndex), Iterator(module, word.bits + HeaderSlots + endIndex) };
        }

        template<typename... Args>
        inline void replace(ASTKind kind, const Args&... args);

        template<typename IndexSource>
        inline IndexedAST withOrigin(IndexSource index);
        template<typename IndexSourceA, typename IndexSourceB>
        inline IndexedAST withOrigin(IndexSourceA first, IndexSourceB last);
        inline IndexedAST positionless();

        inline IndexedAST reconstituteOrigin(IndexPair<u32, u32> leafIndex);
        inline IndexedAST reconstituteOrigin(u32 leafIndex);
        inline IndexedAST reconstituteOrigin();
    };

    struct ClonedAST : public AST {
        inline ClonedAST(AST ast_in):
            AST(ast_in) {}
    };

    struct IndexedAST : public AST {
        // Used to wrap an AST with location information.

        u32 first, last;
        inline IndexedAST(AST ast, u32 first_in, u32 last_in):
            AST(ast), first(first_in), last(last_in) {}

        inline IndexedAST():
            AST(), first(IndexedToken::InvalidIndex), last(IndexedToken::InvalidIndex) {}

        inline IndexPair<u32, u32> origin() {
            return { first, last };
        }
    };

    template<typename IndexSource>
    inline IndexPair<IndexSource, IndexSource> origin(const IndexSource& only_in) {
        return IndexPair(only_in, only_in);
    }

    template<typename IndexSourceA, typename IndexSourceB>
    inline IndexPair<IndexSourceA, IndexSourceB> origin(const IndexSourceA& first_in, const IndexSourceB& second_in) {
        return IndexPair(first_in, second_in);
    }

    inline IndexPair<u32, u32> origin() {
        return { IndexedToken::InvalidIndex, IndexedToken::InvalidIndex };
    }

    inline u32 minIndex(u32 a, u32 b) {
        if (a == IndexedToken::InvalidIndex)
            return b;
        if (b == IndexedToken::InvalidIndex)
            return a;
        return min(a, b);
    }

    inline u32 maxIndex(u32 a, u32 b) {
        if (a == IndexedToken::InvalidIndex)
            return b;
        if (b == IndexedToken::InvalidIndex)
            return a;
        return max(a, b);
    }

    inline IndexPair<u32, u32> span(IndexPair<u32, u32> a, IndexPair<u32, u32> b) {
        return { minIndex(a.first, b.first), maxIndex(a.second, b.second) };
    }

    template<typename IndexSource>
    inline u32 getFirstIndex(const IndexSource& i);
    template<typename IndexSource>
    inline u32 getLastIndex(const IndexSource& i);

    template<>
    inline u32 getFirstIndex(const u32& i) {
        return i;
    }

    template<>
    inline u32 getLastIndex(const u32& i) {
        return i;
    }

    template<>
    inline u32 getFirstIndex(const IndexedToken& t) {
        return t.index;
    }

    template<>
    inline u32 getLastIndex(const IndexedToken& t) {
        return t.index;
    }

    template<>
    inline u32 getFirstIndex(const IndexedAST& t) {
        return t.first;
    }

    template<>
    inline u32 getLastIndex(const IndexedAST& t) {
        return t.last;
    }

    template<typename A, typename B>
    inline u32 getFirstIndex(const IndexPair<A, B>& t) {
        return getFirstIndex(t.first);
    }

    template<typename A, typename B>
    inline u32 getLastIndex(const IndexPair<A, B>& t) {
        return getLastIndex(t.second);
    }

    struct OriginalNode {
        NodeIndex node;

        inline OriginalNode(AST ast):
            node(ast.node) {}

        inline OriginalNode(NodeIndex node_in):
            node(node_in) {}
    };

    template<typename IndexSource>
    inline IndexedAST AST::withOrigin(IndexSource index) {
        return withOrigin(getFirstIndex(index), getLastIndex(index));
    }

    template<typename IndexSourceA, typename IndexSourceB>
    inline IndexedAST AST::withOrigin(IndexSourceA first, IndexSourceB last) {
        return IndexedAST(*this, getFirstIndex(first), getLastIndex(last));
    }

    inline IndexedAST AST::positionless() {
        return IndexedAST(*this, IndexedToken::InvalidIndex, IndexedToken::InvalidIndex);
    }

    inline IndexedAST AST::reconstituteOrigin(IndexPair<u32, u32> origin) {
        return reconstituteOrigin(origin.first);
    }

    inline IndexedAST AST::reconstituteOrigin(u32 leafIndex) {
        if (!isLeaf()) {
            auto o = origin();
            return IndexedAST(*this, o.first, o.second);
        }
        return IndexedAST(*this, leafIndex, leafIndex);
    }

    inline IndexedAST AST::reconstituteOrigin() {
        assert(!isLeaf());
        auto o = origin();
        return IndexedAST(*this, o.first, o.second);
    }

    static_assert(sizeof(ASTWord) == 4);

    struct ChangePosition {
        AST ast;
        i32 child;

        inline ChangePosition():
            child(-1) {}

        inline ChangePosition(AST ast_in):
            ast(ast_in), child(-1) {
            assert(!ast.isLeaf());
        }

        inline ChangePosition(AST ast_in, u32 child_in):
            ast(ast_in), child(child_in) {}

        inline explicit operator bool() const {
            return !!ast;
        }

        inline AST current() {
            if (child == -1)
                return ast;
            return ast.child(child);
        }

        inline IndexedAST indexedCurrent() {
            if (child == -1)
                return ast.reconstituteOrigin();
            return ast.indexedChild(child);
        }

        inline void replaceWith(AST node);
        inline IndexPair<u32, u32> origin() const;
    };

    struct Identifier {
        Symbol name;

        inline Identifier(u32 symbol):
            name(symbol) {}

        inline Identifier(Symbol symbol):
            name(symbol) {}
    };

    struct ModuleOrFunction {
        uptr bits;

        inline ModuleOrFunction(): bits(0) {}

        inline ModuleOrFunction(Scope* scope) {
            if (scope->function) {
                bits = uptr(scope->function);
                assert(!(bits & 1));
            } else {
                bits = uptr(scope->module);
                assert(!(bits & 1));
                bits |= 1;
            }
        }

        inline ModuleOrFunction(Function* function) {
            bits = uptr(function);
            assert(!(bits & 1));
        }

        inline ModuleOrFunction(Module* module) {
            bits = uptr(module);
            assert(!(bits & 1));
            bits |= 1;
        }

        inline bool isModule() const {
            return bits & 1;
        }

        inline bool isFunction() const {
            return !isModule();
        }

        inline Function* function() const {
            assert(isFunction());
            return (Function*)bits;
        }

        inline Module* module() const {
            assert(isModule());
            return (Module*)(bits & ~1ull);
        }

        inline const VariableInfo& varInfo(u32 var) const;
        inline VariableInfo& varInfo(u32 var);
    };

    struct ConstInfo {
        Scope* origin;
        Value value;
    };

    struct ConstOriginKey {
        ModuleOrFunction moduleOrFunction;
        u32 index;

        inline ConstOriginKey(Scope* scope, u32 index_in):
            moduleOrFunction(scope), index(index_in) {}

        inline bool operator==(const ConstOriginKey& other) const {
            return moduleOrFunction.bits == other.moduleOrFunction.bits && index == other.index;
        }

        inline bool operator!=(const ConstOriginKey& other) const {
            return !(operator==(other));
        }
    };

    inline u64 hash(const ConstOriginKey& key) {
        return mixHash(::hash(key.moduleOrFunction.bits), ::hash(key.index));
    }

    struct PackedTypeBounds {
        union {
            struct { TypeIndex lower, upper; };
            u64 bits;
        };

        inline PackedTypeBounds() {
            lower = upper = InvalidType;
        }

        inline PackedTypeBounds(Type lowerBound, Type upperBound) {
            lower = lowerBound.index;
            upper = upperBound.index;
        }
    };

    inline PackedTypeBounds packedBoundsFor(Type type) {
        type = expand(type);
        if (!type.isVar() && !type.isRange())
            return PackedTypeBounds(type, type);
        return PackedTypeBounds(nonVariableLowerBound(type), nonVariableUpperBound(type));
    }

    static_assert(sizeof(PackedTypeBounds) == sizeof(PackedTypeBounds*));

    struct SignatureKey {
        struct Common {
            u32 length, numArgs, hash;
            ScopeIndex instParent;
            PackedTypeBounds ret;
        };
        union {
            struct { Common header; i32 args[6]; };
            struct { Common _; u32 pad[4]; i32* buf; };
        };

        inline SignatureKey() {
            header.length = 0;
        }

        inline ~SignatureKey() {
            if (header.length > 6)
                delete[] buf;
        }

        inline SignatureKey(const SignatureKey& other) {
            if (other.header.length <= 6)
                memory::copy(this, &other, sizeof(SignatureKey));
            else {
                header = other.header;
                buf = new i32[header.length];
                memory::copy(buf, other.buf, sizeof(i32) * header.length);
            }
        }

        inline SignatureKey& operator=(const SignatureKey& other) {
            if (this != &other) {
                if (header.length > 6)
                    delete[] buf;
                if (other.header.length <= 6)
                    memory::copy(this, &other, sizeof(SignatureKey));
                else {
                    header = other.header;
                    buf = new i32[header.length];
                    memory::copy(buf, other.buf, sizeof(i32) * header.length);
                }
            }
            return *this;
        }

        inline SignatureKey(SignatureKey&& other) {
            if (other.header.length <= 6)
                memory::copy(this, &other, sizeof(SignatureKey));
            else {
                header = other.header;
                buf = other.buf;
                other.header.length = 0;
            }
        }

        inline SignatureKey& operator=(SignatureKey&& other) {
            if (this != &other) {
                if (header.length > 6)
                    delete[] buf;
                if (other.header.length <= 6)
                    memory::copy(this, &other, sizeof(SignatureKey));
                else {
                    header = other.header;
                    buf = other.buf;
                    other.header.length = 0;
                }
            }
            return *this;
        }

        inline static SignatureKey create(u32 numArgs, Scope* scope) {
            SignatureKey key;
            key.header.length = numArgs * 2;
            key.header.numArgs = numArgs;
            key.header.instParent = scope->globalIndex;
            key.header.hash = 0;
            key.header.ret.lower = key.header.ret.upper = InvalidType;
            if (key.header.length <= 6) {
                for (u32 i = 0; i < 6; i ++)
                    key.args[i] = InvalidType;
                return key;
            }
            key.buf = new i32[key.header.length];
            return key;
        }

        inline static SignatureKey create(u32 numArgs, u32 numResolutions) {
            SignatureKey key;
            key.header.length = numArgs * 2 + numResolutions;
            key.header.numArgs = numArgs;
            key.header.instParent = InvalidScope;
            key.header.hash = 0;
            key.header.ret.lower = key.header.ret.upper = InvalidType;
            if (key.header.length <= 6) {
                for (u32 i = 0; i < numArgs * 2; i ++)
                    key.args[i] = InvalidType;
                for (u32 i = numArgs * 2; i < key.header.length; i ++)
                    key.args[i] = -1;
                return key;
            }
            key.buf = new i32[key.header.length];
            return key;
        }

        inline void setReturnType(PackedTypeBounds bounds) {
            header.ret = bounds;
        }

        inline void setParameterType(u32 i, PackedTypeBounds bounds) {
            i32* dest = header.length <= 6 ? args : buf;
            dest[i * 2] = bounds.lower;
            dest[i * 2 + 1] = bounds.upper;
        }

        inline void setResolution(u32 i, u32 index) {
            i32* dest = header.length <= 6 ? args : buf;
            dest[header.numArgs * 2 + i] = index;
        }

        inline void setResolutions(const_slice<u32> resolutions) {
            i32* dest = header.length <= 6 ? args : buf;
            dest += header.numArgs * 2;
            assert(resolutions.size() == header.length - header.numArgs * 2);
            memory::copy(dest, resolutions.data(), resolutions.size() * sizeof(i32));
        }

        inline void computeHash() {
            u64 h = mixHash(10492018930511853907ull, intHash(header.ret.bits));
            i32* data = header.length <= 6 ? args : buf;
            for (u32 i = 0; i < header.numArgs; i ++)
                h = mixHash(h, intHash(((u64*)data)[i]));
            if (header.instParent != InvalidScope)
                h = mixHash(h, intHash(header.instParent));
            else for (u32 i = header.numArgs * 2; i < header.length; i ++)
                h = mixHash(h, intHash(data[i]));
            header.hash = h;
        }

        inline bool operator==(const SignatureKey& other) const {
            if (other.header.length != header.length)
                return false;
            if (other.header.hash != header.hash)
                return false;
            if (header.ret.bits != other.header.ret.bits)
                return false;
            if (header.instParent != other.header.instParent)
                return false;
            const i32* data = header.length <= 6 ? args : buf;
            const i32* otherData = header.length <= 6 ? other.args : other.buf;
            for (u32 i = 0; i < header.length; i ++) if (data[i] != otherData[i])
                return false;
            return true;
        }

        inline bool operator!=(const SignatureKey& other) const {
            return !operator==(other);
        }
    };

    struct PackedTypeBoundsLogger {
        TypeSystem* sys;
        PackedTypeBounds bounds;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const PackedTypeBoundsLogger& ptbl) {
        if (ptbl.bounds.lower == ptbl.bounds.upper)
            return format(io, ptbl.sys->get(ptbl.bounds.lower));
        return format(io, '[', ptbl.sys->get(ptbl.bounds.lower), ", ", ptbl.sys->get(ptbl.bounds.upper), ']');
    }

    struct SignatureKeyLogger {
        TypeSystem* sys;
        const SignatureKey& key;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const SignatureKeyLogger& kl) {
        io = format(io, PackedTypeBoundsLogger { kl.sys, kl.key.header.ret });
        io = format(io, "(");
        auto data = kl.key.header.length <= 6 ? kl.key.args : kl.key.buf;
        for (u32 i = 0; i < kl.key.header.numArgs; i ++) {
            if (i > 0)
                io = format(io, ", ");
            PackedTypeBounds bounds;
            bounds.lower = data[i * 2];
            bounds.upper = data[i * 2 + 1];
            io = format(io, PackedTypeBoundsLogger { kl.sys, bounds });
        }
        io = format(io, ")");
        if (kl.key.header.instParent != InvalidScope)
            io = format(io, " @ ", kl.key.header.instParent);
        else {
            if (kl.key.header.length != kl.key.header.numArgs * 2)
                io = format(io, " + ");
            for (u32 i = kl.key.header.numArgs * 2; i < kl.key.header.length; i ++) {
                if (i > kl.key.header.numArgs * 2)
                    io = format(io, ", ");
                io = format(io, data[i]);
            }
        }
        return io;
    }

    inline u64 hash(const SignatureKey& key) {
        return key.header.hash;
    }

    struct TypesKey {
        union {
            struct { u32 length; u32 hash; TypeIndex args[2]; };
            struct { u32 : 32; u32 : 32; TypeIndex* buf; };
        };

        inline TypesKey() {}

        inline ~TypesKey() {
            if (length > 2)
                delete[] buf;
        }

        inline TypesKey(const TypesKey& other) {
            if (other.length <= 2)
                memory::copy(this, &other, sizeof(TypesKey));
            else {
                length = other.length;
                hash = other.hash;
                buf = new TypeIndex[length];
                memory::copy(buf, other.buf, sizeof(TypeIndex) * length);
            }
        }

        inline TypesKey& operator=(const TypesKey& other) {
            if (this != &other) {
                if (length > 2)
                    delete[] buf;
                if (other.length <= 2)
                    memory::copy(this, &other, sizeof(TypesKey));
                else {
                    length = other.length;
                    hash = other.hash;
                    buf = new TypeIndex[length];
                    memory::copy(buf, other.buf, sizeof(TypeIndex) * length);
                }
            }
            return *this;
        }

        inline TypesKey(TypesKey&& other) {
            if (other.length <= 2)
                memory::copy(this, &other, sizeof(TypesKey));
            else {
                length = other.length;
                hash = other.hash;
                buf = other.buf;
                other.length = 0;
            }
        }

        inline TypesKey& operator=(TypesKey&& other) {
            if (this != &other) {
                if (length > 2)
                    delete[] buf;
                if (other.length <= 2)
                    memory::copy(this, &other, sizeof(TypesKey));
                else {
                    length = other.length;
                    hash = other.hash;
                    buf = other.buf;
                    other.length = 0;
                }
            }
            return *this;
        }

        inline static TypesKey withLength(u32 length) {
            TypesKey key;
            key.length = length;
            key.hash = 0;
            if (length <= 2) {
                key.args[0] = key.args[1] = InvalidType;
                return key;
            }
            key.buf = new TypeIndex[length];
            return key;
        }

        inline void setParameterType(u32 i, TypeIndex type) {
            (length <= 2 ? args : buf)[i] = type;
        }

        inline void computeHash() {
            u64 h = 10492018930511853907ull;
            if (length <= 2)
                h = mixHash(h, intHash(args[0]));
            else for (u32 i = 0; i < length; i ++)
                h = mixHash(h, intHash(buf[i]));
            hash = h;
        }

        inline bool operator==(const TypesKey& other) const {
            if (other.length != length)
                return false;
            if (other.hash != hash)
                return false;
            if (length <= 2)
                return args[0] == other.args[0] && args[1] == other.args[1];

            for (u32 i = 0; i < length; i ++) if (buf[i] != other.buf[i])
                return false;
            return true;
        }

        inline TypeIndex parameterType(u32 i) const {
            assert(i < length);
            return (length <= 2 ? args : buf)[i];
        }

        inline bool operator!=(const TypesKey& other) const {
            return !operator==(other);
        }
    };

    struct TypesKeyLogger {
        TypeSystem* sys;
        const TypesKey& key;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const TypesKeyLogger& kl) {
        io = format(io, "(");
        for (u32 i = 0; i < kl.key.length; i ++) {
            if (i > 0)
                io = format(io, ", ");
            TypeIndex t = kl.key.length <= 2 ? kl.key.args[i] : kl.key.buf[i];
            io = format(io, kl.sys->get(t));
        }
        return format(io, ")");
    }

    inline u64 hash(const TypesKey& key) {
        return key.hash;
    }

    struct InferenceContext;

    using IntrinsicTypeFactory = TypeIndex(*)(InferenceContext&, Module*, u16);
    using IntrinsicTransformer = AST(*)(Module*, IndexPair<u32, u32>, Scope*, const_slice<ASTWord>, TypeIndex, const_slice<TypeIndex>);

    struct Intrinsic {
        IntrinsicTypeFactory typeFactory;
        IntrinsicTransformer transform;

        inline Intrinsic(): typeFactory(nullptr), transform(nullptr) {}
        inline Intrinsic(IntrinsicTypeFactory type_in, IntrinsicTransformer transform_in): typeFactory(type_in), transform(transform_in) {}

        inline operator bool() const {
            return typeFactory;
        }
    };

    struct Capture {
        u32 index;
        TypeIndex type : 24;
        u32 byRef : 1, isState : 1, pad : 6;
    };

    struct Function {
        Compilation* compilation;
        Module* module;
        Function* parent;
        NodeIndex decl;
        u32 index, globalIndex, anonymousIndex;
        TypeIndex typeIndex = InvalidType;
        Symbol name, mangledName = InvalidSymbol;
        vec<VariableInfo, 8> locals;
        vec<ConstInfo, 8> constants;
        map<ConstOriginKey, u32> importedConstants;
        vec<NodeIndex> constDeclOrder;
        vec<NodeIndex, 4> typeParameterDecls;
        u32 numTemps = 0;
        u32 isConst : 1 = 0, isGeneric : 1 = 0, isInstantiation : 1 = 0, noMangling : 1 = 0, isVariadic : 1 = 0, isCoroutine : 1 = 0;
        Function* generic = nullptr; // Generic version of this function we were instantiated from, if applicable.
        u64 genericHash = 0; // Hash of this function's body, used as a discriminator for the binary symbols of its instantiations.
        AST thisOperand;
        Scope* methodScope = nullptr; // Only used for generic function instantiations, necessary to mangle the final symbol.
        SignatureKey initialKey;
        Intrinsic intrinsic;
        u32 jasmineClosureVar;

        // Type expressions we need to resolve after constant evaluation.
        vec<NodeIndex> typesThatNeedConst;

        // Regions for the parameters of this function, filled in during memory analysis.
        vec<RegionIndex, 4> lifetimeSignature;

        // Required constraints between the variables in the function's lifetime signature.
        vec<ParameterConstraint> lifetimeConstraints;

        // Local indices of captured variables, so we don't have to search the whole locals array.
        vec<Capture, 4> captures;

        union {
            map<SignatureKey, Function*>* instantiations = nullptr; // Cache of instantiations of this function.
            Function* forward;
        };

        // The generic type is used a little strangely. We keep this as the
        // authoritative "base copy" of the type, basically whatever we know
        // about the generic function's type before instantiation. We never use
        // this type directly for unification or typechecking - before that, we
        // cloneGenericType() it to get a fresh copy but with renamed
        // variables. That way, each instantiation gets its own set of
        // variables, but we don't need to instantiate just to check whether a
        // given set of parameters can unify against the overall signature (and
        // are a reasonable candidate for instantiation).
        TypeIndex genericType = InvalidType;

        inline Function(Compilation* compilation_in, TypeIndex type, Symbol name, bool isGeneric, Intrinsic intrinsic);
        inline Function(Module* module_in, Function* parent_in, NodeIndex decl_in);
        inline Function(Module* module_in, Function* parent_in, NodeIndex decl_in, Symbol name_in);

        inline Local addLocalOverload(Overloads* overloads);

        inline Local addLocal(VariableKind kind, AST decl, Symbol name) {
            return addLocal(kind, decl, InvalidType, name);
        }

        inline Local addLocal(VariableKind kind, AST decl, TypeIndex type, Symbol name) {
            VariableInfo info;
            info.type = type;
            info.scope = VariableInfo::Local;
            info.kind = kind;
            info.decl = decl.node;
            info.name = name;
            locals.push(info);
            return Local(locals.size() - 1);
        }

        inline Local addLocalConstant(VariableKind kind, AST decl, Symbol name) {
            VariableInfo info;
            info.type = InvalidType;
            info.scope = VariableInfo::Local;
            info.kind = kind;
            info.constantIndex = constants.size();
            info.name = name;
            locals.push(info);

            ConstInfo constInfo;
            constInfo.origin = decl.scope();
            constInfo.value = boxUnsigned(info.constantIndex);
            constants.push(constInfo);

            return Local(locals.size() - 1);
        }

        inline Local addConstantIndirect(Scope* scope, u32 constantIndex, Symbol name);
        inline Local addLocalFunction(VariableKind kind, Function* function);
        inline Local addLocalNamespace(Namespace* ns);
        inline Local addLocalGenericType(GenericType* genericType);

        inline Local addLocalIndirect(ScopeIndex scope, u32 index) {
            VariableInfo info;
            info.type = InvalidType;
            info.decl = InvalidNode;
            info.kind = VariableKind::Forward;
            info.scope = VariableInfo::Local;
            info.defScope = scope;
            info.index = index;
            locals.push(info);
            return Local(locals.size() - 1);
        }

        inline Local addLocalCapture(ScopeIndex scope, u32 index, TypeIndex type) {
            VariableInfo info;
            info.type = InvalidType;
            info.decl = InvalidNode;
            info.kind = VariableKind::Capture;
            info.scope = VariableInfo::Local;
            info.defScope = scope;
            info.index = index;
            locals.push(info);
            captures.push({ locals.size() - 1, type, false, false });
            return Local(locals.size() - 1);
        }

        inline void markCaptureByRef(u32 capture);

        inline Local addTemp(TypeIndex type);

        inline Local addTemp() {
            return addTemp(InvalidType);
        }

        Type cloneGenericType();

        inline Type type() const;

        u64 computeHash();
    };

    inline Function* expand(Function* function) {
        if (!function->isInstantiation)
            return function;
        if (function->forward)
            return function->forward;
        return function;
    }

    struct Overloads {
        Module* module;
        u32 index;
        Symbol name;
        ::set<Function*, 8> functions;

        inline void add(Function* function) {
            name = function->name;
            functions.insert(function);
        }

        inline void add(Overloads* overloads) {
            name = overloads->name;
            for (Function* f : overloads->functions)
                functions.insert(f);
        }

        template<typename Func>
        inline void forEachFunction(Func&& func) {
            for (Function* m : functions) {
                func(m);
            }
        }
    };

    struct TypeInstantiation {
        TypeIndex type;
        NodeIndex node;
    };

    struct GenericType {
        Module* module;
        u32 index;
        Symbol name;
        NodeIndex decl, parameterList;
        TypeIndex placeholder = InvalidType;
        Scope* parentScope;

        inline GenericType(Module* module_in, u32 index_in, Symbol name_in, AST decl_in, Scope* parentScope_in):
            module(module_in), index(index_in), name(name_in), decl(decl_in.node), parameterList(decl_in.child(1).node), parentScope(parentScope_in) {}

        map<TypesKey, TypeInstantiation>* instantiations = nullptr; // Cache of instantiations of this generic type.
    };

    struct Namespace {
        Module* module;
        u32 index;
        NamespaceTree* node;
        Namespace* origin = nullptr;
        vec<Scope*, 4> constituentScopes;
        ::set<Namespace*, 4> parents;

        inline Namespace(Module* module_in, u32 index_in, NamespaceTree* node_in):
            module(module_in), index(index_in), node(node_in) {}

        inline void addScope(Scope* scope) {
            constituentScopes.push(scope);
        }

        inline void addParent(Namespace* parent) {
            assert(parent->parents.find(this) == parent->parents.end());
            parents.insert(parent);
        }

        inline void setOrigin(Namespace* parent) {
            origin = parent->rootOrigin();
            addParent(parent);
        }

        inline Namespace* rootOrigin() {
            if (!origin)
                return this;
            Namespace* result = origin;
            while (result->origin)
                result = result->origin;
            return result;
        }

        inline Symbol name() const {
            return node->name;
        }

        Scope::FindResult lookup(Symbol name) {
            for (Scope* scope : constituentScopes) {
                if (auto result = scope->findLocal(name))
                    return result;
            }
            for (Namespace* parent : parents) {
                if (auto result = parent->lookup(name))
                    return result;
            }
            return Scope::FindResult();
        }

        Scope::FindResult lookupMethodOnly(Symbol name) {
            for (Scope* scope : constituentScopes) {
                if (auto result = scope->findMethodOnly(name, false))
                    return result;
            }
            for (Namespace* parent : parents) {
                if (auto result = parent->lookupMethodOnly(name))
                    return result;
            }
            return Scope::FindResult();
        }

        template<typename Func>
        void forEachDefinition(Func&& func);
    };

    struct VariableHandle {
        Scope* scope;
        bool g;
        u32 i;

        inline VariableHandle():
            scope(nullptr), i(0) {}

        inline VariableHandle(Scope* scope_in, u32 index_in):
            scope(scope_in), g(!scope_in->function), i(index_in) {}

        inline operator bool() const {
            return scope;
        }

        inline const VariableInfo& info() const;
        inline VariableHandle expand() const;
        inline bool isGlobal() const { return g; }
        inline u32 index() const { return i; }
        inline VariableKind kind() const;
        inline void setKind(VariableKind kind);
        inline void setGenericType(GenericType* generic);
        inline TypeIndex type() const;
        inline void setType(Type type);
        inline void setType(TypeIndex type);
        inline Symbol name() const;
        inline bool hasDecl() const;
        inline AST decl() const;
    };

    struct FieldId {
        u32 id;

        inline FieldId(u32 id_in): id(id_in) {}
    };

    struct ConstId {
        u32 id;

        inline ConstId(u32 id_in): id(id_in) {}
    };

    struct Constant {
        union {
            i64 intConst;
            u64 uintConst;
            f64 floatConst;
            u32 stringConst;
            bool boolConst;
            u32 charConst;
        };
        enum Kind {
            Int, Unsigned, Float, String, Bool, Char
        };
        Kind kind;

        inline static Constant IntConst(i64 i) {
            return { .intConst = i, .kind = Int };
        }

        inline static Constant UnsignedConst(u64 i) {
            return { .uintConst = i, .kind = Unsigned };
        }

        inline static Constant FloatConst(f64 f) {
            return { .floatConst = f, .kind = Float };
        }

        inline static Constant StringConst(Symbol s) {
            return { .stringConst = s.symbol, .kind = String };
        }

        inline static Constant BoolConst(bool b) {
            return { .boolConst = b, .kind = Bool };
        }

        inline static Constant CharConst(u32 c) {
            return { .charConst = c, .kind = Char };
        }

        inline bool operator==(const Constant& other) const {
            if (kind != other.kind)
                return false;
            switch (kind) {
                case Int:
                    return intConst == other.intConst;
                case Unsigned:
                    return uintConst == other.uintConst;
                case Float:
                    return floatConst == other.floatConst;
                case String:
                    return stringConst == other.stringConst;
                case Bool:
                    return boolConst == other.boolConst;
                case Char:
                    return charConst == other.charConst;
            }
        }

        inline bool operator!=(const Constant& other) const {
            return !operator==(other);
        }
    };

    inline u64 hash(const Constant& constant) {
        u64 h = ::hash(i64(constant.kind)) * 4303321134630290291ull;
        switch (constant.kind) {
            case Constant::Int:
                return h + ::hash(constant.intConst);
            case Constant::Unsigned:
                return h + ::hash(constant.uintConst);
            case Constant::Float:
                return h + ::hash(bitcast<u64>(constant.floatConst));
            case Constant::String:
                return h + ::hash(constant.stringConst);
            case Constant::Bool:
                return h + ::hash((u32)constant.boolConst);
            case Constant::Char:
                return h + ::hash(constant.charConst);
        }
    }

    struct InlineResult {
        u32 canIntern : 1;
        i32 payload : ASTWord::ConstantBits;
    };

    inline u64 hash(Overloads* overloads) {
        return ::hash(u64(overloads));
    }

    inline u64 hash(Namespace* ns) {
        return ::hash(u64(ns));
    }

    inline u64 hash(NamespaceTree* node) {
        return ::hash(u64(node));
    }

    enum class MissingTag {
        Missing
    };

    using enum MissingTag;

    struct NodeOrigin {
        u32 isIndex : 1;
        u32 index : 31;
    };

    struct Module : public ArtifactData {
        Compilation* compilation;
        TypeSystem* types;

        // These two vectors hold the AST itself, each AST node is comprised of
        // one or more words in `astWords`, and all non-leaf AST nodes map
        // their node index to their starting word index via `ast`.
        vec<ASTWord, 24> astWords;
        vec<u32, 8> ast;

        // These vectors store associated data for each non-leaf node, filled
        // in in later passes.
        vec<TypeIndex, 8> nodeTypes;
        vec<ScopeIndex, 8> nodeScopes;

        // These two structures store interned constants - integers, floats,
        // and other literal values that we couldn't cram into a single AST
        // word.
        vec<Constant, 8> constantList;
        map<Constant, u32> constants;

        // These arrays allow us to map from indices to instances of other
        // compiler structures. Some of these are owned by our module
        // (identifiable by the instance storing this module in its `module`
        // field, generally), while others are imported from elsewhere.
        vec<Function*, 8> functions;
        vec<Scope*> scopes;
        vec<Namespace*, 4> namespaces;
        vec<Overloads*, 4> overloads;
        vec<GenericType*, 4> genericTypes;
        vec<ConstInfo, 8> globalConstants;

        // These maps associate imported instances of compiler structures,
        // usually based on referential identity, with the local indices of
        // these structures in the current module. Since this module doesn't
        // own these instances, it can't guarantee that they are only imported
        // once, so these maps are necessary to ensure a unique bidirectional
        // mapping from instance to local id.
        map<ConstOriginKey, u32> importedConstants;
        map<Function*, u32> importedFunctions;
        map<Overloads*, u32> importedOverloads;
        map<GenericType*, u32> importedGenericTypes;
        map<Scope*, ScopeIndex> importedScopes;

        // The globals array comprises the variable information for all
        // definitions reachable from the top-level that are not within a
        // function body.
        vec<VariableInfo, 8> globals;

        // Because we erase namespace information after the name resolution
        // pass, but namespaces are significant for mangling names of globals,
        // we track the parent namespaces of each global here.
        vec<NamespaceTree*, 8> globalParentNamespaces;

        // The const decl order specifies the order of evaluation for top-level
        // constants. This is needed because locally-defined constants might be
        // interspersed with imported constants in our constants array, and we
        // don't want to re-evaluate them.
        vec<NodeIndex> constDeclOrder;

        // This holds a list of type definitions we import cases from via use
        // statements, which we want to specially resolve before anything else
        // to discover if they're secretly generic.
        vec<pair<Scope*, NodeIndex>> possiblyGenericTypeImports;

        // The literal text contents associated with this module, plus the byte
        // offsets of the start of each line.
        const_slice<i8> source;
        vec<u32> lineOffsets;

        // Optional list of tokens resulting from lexing the source. Typically
        // not actually present/nulled, but recovered during error reporting.
        const_slice<Token> tokens;

        // Stores an index per non-leaf node indicating where in
        // childTokenOffsets the node's origin information can be found.
        vec<u32, 8> nodeOrigins;

        // Stores token indices per node, starting at nodeOrigins[nodeIndex].
        // Each node starts with two indices indicating its bounds, then an
        // index per child encoding either another node index or a single token
        // index for leaf children.
        vec<NodeOrigin> nodeOriginInfo;

        // Populated after memory analysis pass, tracks which type indices we
        // call a constructor/destructor for, so that during code generation we
        // can lazily generate any that weren't generated by another module in
        // this compilation.
        biasedset<256> needsConstructor, needsDestructor, constructorDestructorInited;

        // Which node is the top-level scope.
        NodeIndex topLevel;

        // Which instantiated generic functions should have their code be
        // generated as part of this module.
        ::set<Function*> instantiationsToGenerate;

        // Type expressions we need to resolve after constant evaluation.
        vec<NodeIndex> typesThatNeedConst;

        u32 numTemps = 0;
        Symbol name;
        bool noMangling = false;
        bool isMain = true;

        inline Module(Compilation* compilation_in, Artifact* artifact_in, const_slice<i8> source, vec<u32>&& lineOffsets);
        ~Module() override;

        inline u32 intern(Constant constant) {
            auto it = constants.find(constant);
            if (it != constants.end())
                return it->value;
            else {
                constants.put(constant, constantList.size());
                constantList.push(constant);
                return constantList.size() - 1;
            }
        }

        inline maybe<const_slice<i8>> getSource() override {
            return some<const_slice<i8>>(source);
        }

        inline maybe<const_slice<u32>> getLineOffsets() override {
            return some<const_slice<u32>>(lineOffsets);
        }

        inline InlineResult tryIntern(Constant constant) {
            switch (constant.kind) {
                case Constant::Int:
                    if LIKELY(fitsSigned<ASTWord::ConstantBits>(constant.intConst))
                        return { .canIntern = true, .payload = (i32)constant.intConst };
                    return { .canIntern = false, .payload = (i32)intern(constant) };
                case Constant::Unsigned:
                    if LIKELY(fitsUnsigned<ASTWord::ConstantBits>(constant.uintConst))
                        return { .canIntern = true, .payload = (i32)constant.uintConst };
                    return { .canIntern = false, .payload = (i32)intern(constant) };
                case Constant::Float: {
                    u64 bits = bitcast<u64>(constant.floatConst);
                    constexpr u32 shiftAmount = 64 - ASTWord::ConstantBits;
                    if (!(bits & (1ull << shiftAmount) - 1))
                        return { .canIntern = true, .payload = (i32)(bits >> shiftAmount) };
                    return { .canIntern = false, .payload = (i32)intern(constant) };
                }
                case Constant::String:
                    // Strings are special-cased; since they're just symbols, and we require that
                    // symbols be stored losslessly in AST nodes, we skip the inline bit and use
                    // the symbol field of the AST word to store the string. This is handled in the
                    // caller of this function.
                    return { .canIntern = true, .payload = (i32)constant.stringConst };
                case Constant::Bool:
                    return { .canIntern = true, .payload = constant.boolConst ? 1 : 0 };
                case Constant::Char:
                    static_assert(ASTWord::ConstantBits >= 21); // Enough to store any one codepoint.
                    return { .canIntern = true, .payload = (i32)constant.charConst };
            }
        }

        inline Constant valueOf(ASTWord ast) {
            assert(ast.isLeaf());
            switch (ast.kind) {
                case ASTWord::Int:
                    if (ast.isInline)
                        return Constant::IntConst(ast.inlineSigned);
                    else
                        return constantList[ast.constantIndex];
                case ASTWord::Hole:
                case ASTWord::Unsigned:
                    if (ast.isInline)
                        return Constant::UnsignedConst(ast.inlineUnsigned);
                    else
                        return constantList[ast.constantIndex];
                case ASTWord::Float: {
                    constexpr u64 shiftAmount = 64 - ASTWord::ConstantBits;
                    if (ast.isInline)
                        return Constant::FloatConst(bitcast<f64>(u64(ast.inlineUnsigned) << shiftAmount));
                    else
                        return constantList[ast.constantIndex];
                }
                case ASTWord::String:
                    return Constant::StringConst(ast.symbol);
                case ASTWord::Bool:
                    return Constant::BoolConst(ast.inlineUnsigned);
                case ASTWord::Char:
                    return Constant::CharConst(ast.inlineUnsigned);
                default:
                    unreachable("Not a constant AST node!");
            }
        }

        inline AST getTopLevel() {
            return node(topLevel);
        }

        inline void setTopLevel(AST ast) {
            topLevel = ast.node;
            tempTopLevel = nullptr;
        }

        inline AST addLeaf(ASTKind kind, const Identifier& identifier) {
            assert(kind == ASTKind::Ident || kind == ASTKind::Literal);
            ASTWord ast;
            ast.kind = kind;
            ast.symbol = identifier.name.symbol;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, const Local& variable) {
            assert(kind == ASTKind::Local
                || kind == ASTKind::Const
                || kind == ASTKind::Capture
                || kind == ASTKind::Typename);
            assert(nodeScopes.size() != 0); // Should only be producing these after scope resolution.
            ASTWord ast;
            ast.kind = kind;
            ast.id = variable.index;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, const Global& variable) {
            assert(kind == ASTKind::Global
                || kind == ASTKind::GlobalConst
                || kind == ASTKind::GlobalTypename);
            assert(nodeScopes.size() != 0); // Should only be producing these after scope resolution.
            ASTWord ast;
            ast.kind = kind;
            ast.id = variable.index;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, const MissingTag& missingTag) {
            assert(kind == ASTKind::Missing);
            return addLeaf(kind);
        }

        inline AST addLeaf(ASTKind kind, const Constant& constant) {
            switch (constant.kind) {
                case Constant::Int:
                    assert(kind == ASTKind::Int);
                    break;
                case Constant::Unsigned:
                    assert(kind == ASTKind::Unsigned || kind == ASTKind::Hole);
                    break;
                case Constant::Float:
                    assert(kind == ASTKind::Float);
                    break;
                case Constant::String:
                    assert(kind == ASTKind::String);
                    break;
                case Constant::Bool:
                    assert(kind == ASTKind::Bool);
                    break;
                case Constant::Char:
                    assert(kind == ASTKind::Char);
                    break;
            }
            ASTWord ast;
            ast.kind = kind;
            if (constant.kind == Constant::String) {
                ast.symbol = constant.stringConst;
                this->astWords.push(ast);
                return AST(this, 0, this->astWords.size() - 1);
            }
            auto internResult = tryIntern(constant);
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, const ConstId& field) {
            assert(kind == ASTKind::Const || kind == ASTKind::GlobalConst);
            assert(nodeScopes.size() != 0); // Should only be producing these after scope resolution.
            ASTWord ast;
            ast.kind = kind;
            auto internResult = tryIntern(Constant::UnsignedConst(field.id));
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, const FieldId& field) {
            assert(kind == ASTKind::Field);
            assert(nodeScopes.size() != 0); // Should only be producing these after scope resolution.
            ASTWord ast;
            ast.kind = kind;
            auto internResult = tryIntern(Constant::UnsignedConst(field.id));
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, Function* const& function) {
            assert(kind == ASTKind::ResolvedFunction);
            assert(nodeScopes.size() != 0); // Should only be producing these after scope resolution.
            ASTWord ast;
            ast.kind = kind;
            auto internResult = tryIntern(Constant::UnsignedConst(functionIndex(function)));
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, Overloads* const& overloads) {
            assert(kind == ASTKind::ResolvedOverloads);
            assert(nodeScopes.size() != 0); // Should only be producing these after scope resolution.
            ASTWord ast;
            ast.kind = kind;
            auto internResult = tryIntern(Constant::UnsignedConst(overloadIndex(overloads)));
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, Namespace* const& ns) {
            assert(kind == ASTKind::ResolvedNamespace);
            ASTWord ast;
            ast.kind = kind;
            auto internResult = tryIntern(Constant::UnsignedConst(ns->index));
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        inline AST addLeaf(ASTKind kind, GenericType* const& genericType) {
            assert(kind == ASTKind::ResolvedGenericType);
            ASTWord ast;
            ast.kind = kind;
            auto internResult = tryIntern(Constant::UnsignedConst(genericTypeIndex(genericType)));
            ast.isInline = internResult.canIntern;
            ast.constantIndex = internResult.payload;
            return AST(this, ast);
        }

        template<typename... Args>
        AST addLeaf(ASTKind kind) {
            ASTWord ast;
            ast.kind = kind;
            return AST(this, ast);
        }

        template<typename... Args>
        AST addLeaf(ASTKind kind, const Args&... args) {
            unreachable("Should have used one of the specializations.");
        }

        inline u32 computeArity() {
            return 0;
        }

        template<typename... Args>
        inline u32 computeArity(const Identifier&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const Local&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const Global&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const Constant&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const MissingTag&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const FieldId&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const ConstId&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(Function* const&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(Overloads* const&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(Namespace* const&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(GenericType* const&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const IndexedAST&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const ClonedAST&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename... Args>
        inline u32 computeArity(const ASTWord&, const Args&... args) { return 1 + computeArity(args...); }
        template<typename T, u32 N, typename... Args>
        inline u32 computeArity(const vec<T, N>& vec, Args... args) {
            u32 arity = computeArity(args...);
            for (const auto& i : vec)
                arity += computeArity(i);
            return arity;
        }
        template<typename T, typename... Args>
        inline u32 computeArity(const const_slice<T>& slice, Args... args) {
            u32 arity = computeArity(args...);
            for (const auto& i : slice)
                arity += computeArity(i);
            return arity;
        }

        inline void addChild(const ASTWord& word) {
            astWords.pushUnchecked(word);
        }

        inline void addChild(const Local& local) {
            astWords.pushUnchecked(addLeaf(ASTKind::Local, local).firstWord());
        }

        inline void addChild(const Global& global) {
            astWords.pushUnchecked(addLeaf(ASTKind::Global, global).firstWord());
        }

        inline void addChild(const Identifier& ident) {
            astWords.pushUnchecked(addLeaf(ASTKind::Ident, ident).firstWord());
        }

        inline void addChild(const MissingTag& ident) {
            astWords.pushUnchecked(addLeaf(ASTKind::Missing).firstWord());
        }

        inline void addChild(const FieldId& field) {
            astWords.pushUnchecked(addLeaf(ASTKind::Field, field).firstWord());
        }

        inline void addChild(const ConstId& constant) {
            unreachable("Constant ids should not be included directly in AST constructors.");
        }

        inline void addChild(Namespace* const& ns) {
            astWords.pushUnchecked(addLeaf(ASTKind::ResolvedNamespace, ns).firstWord());
        }

        inline void addChild(Function* const& function) {
            astWords.pushUnchecked(addLeaf(ASTKind::ResolvedFunction, function).firstWord());
        }

        inline void addChild(Overloads* const& overloads) {
            astWords.pushUnchecked(addLeaf(ASTKind::ResolvedOverloads, overloads).firstWord());
        }

        inline void addChild(GenericType* const& genericType) {
            astWords.pushUnchecked(addLeaf(ASTKind::ResolvedGenericType, genericType).firstWord());
        }

        inline void addChild(const Constant& constant) {
            switch (constant.kind) {
                case Constant::Int:
                    astWords.pushUnchecked(addLeaf(ASTKind::Int, constant).firstWord());
                    break;
                case Constant::Unsigned:
                    astWords.pushUnchecked(addLeaf(ASTKind::Unsigned, constant).firstWord());
                    break;
                case Constant::Float:
                    astWords.pushUnchecked(addLeaf(ASTKind::Float, constant).firstWord());
                    break;
                case Constant::String:
                    astWords.pushUnchecked(addLeaf(ASTKind::String, constant).firstWord());
                    break;
                case Constant::Bool:
                    astWords.pushUnchecked(addLeaf(ASTKind::Bool, constant).firstWord());
                    break;
                case Constant::Char:
                    astWords.pushUnchecked(addLeaf(ASTKind::Char, constant).firstWord());
                    break;
            }
        }

        inline void addChild(const IndexedAST& ast) {
            if (ASTWord::isLeaf(ast.kind()))
                astWords.pushUnchecked(ast.firstWord());
            else {
                ASTWord word;
                word.makeRef(ast.node);
                astWords.pushUnchecked(word);
            }
        }

        inline void addChild(const ClonedAST& ast) {
            if (ASTWord::isLeaf(ast.kind()))
                astWords.pushUnchecked(ast.firstWord());
            else {
                ASTWord word;
                word.makeRef(ast.node);
                astWords.pushUnchecked(word);
            }
        }

        inline void addChildren() {}

        template<typename T, typename... Args>
        inline void addChildren(const T& child, const Args&... args) {
            addChild(child);
            addChildren(args...);
        }

        template<typename T, u32 N, typename... Args>
        inline void addChildren(const vec<T, N>& vec, const Args&... args) {
            for (auto child : vec)
                addChild(child);
            addChildren(args...);
        }

        template<typename T, typename... Args>
        inline void addChildren(const const_slice<T>& slice, const Args&... args) {
            for (auto child : slice)
                addChild(child);
            addChildren(args...);
        }

        template<typename... Args>
        inline void setupOrigins(AST result, NoOriginTag origin, const Args&... args) {
            nodeOrigins.push(nodeOriginInfo.size());
            nodeOriginInfo.push({ .isIndex = 1, .index = IndexedToken::InvalidIndex });
            nodeOriginInfo.push({ .isIndex = 1, .index = IndexedToken::InvalidIndex });
            for (u32 i = 0; i < result.arity(); i ++) {
                AST child = result.child(i);
                if (child.isLeaf())
                    nodeOriginInfo.push({ .isIndex = 1, .index = IndexedToken::InvalidIndex });
                else
                    nodeOriginInfo.push({ .isIndex = 0, .index = child.node });
            }
        }

        inline void writeAdditionalOrigin(NodeOrigin*& ptr, const IndexedAST& ast) {
            if (ast.isLeaf())
                *ptr = { .isIndex = 1, .index = ast.first };
            ptr ++;
        }

        inline void writeAdditionalOrigin(NodeOrigin*& ptr, const vec<IndexedAST>& asts) {
            for (const auto& ast : asts)
                writeAdditionalOrigin(ptr, ast);
        }

        template<typename T>
        inline void writeAdditionalOrigin(NodeOrigin*& ptr, const T& t) {
            ptr ++;
        }

        inline void writeAdditionalOrigins(NodeOrigin*) {}

        template<typename T, typename... Args>
        inline void writeAdditionalOrigins(NodeOrigin* ptr, const T& t, const Args&... args) {
            writeAdditionalOrigin(ptr, t);
            writeAdditionalOrigins(ptr, args...);
        }

        template<typename... Args>
        inline void setupOrigins(AST result, IndexPair<u32, u32> origin, const Args&... args) {
            nodeOrigins.push(nodeOriginInfo.size());
            nodeOriginInfo.push({ .isIndex = 1, .index = origin.first });
            nodeOriginInfo.push({ .isIndex = 1, .index = origin.second });
            auto size = nodeOriginInfo.size();
            for (u32 i = 0; i < result.arity(); i ++) {
                AST child = result.child(i);
                if (child.isLeaf())
                    nodeOriginInfo.push({ .isIndex = 1, .index = IndexedToken::InvalidIndex });
                else
                    nodeOriginInfo.push({ .isIndex = 0, .index = child.node });
            }
            writeAdditionalOrigins(nodeOriginInfo.data() + size, args...);
        }

        template<typename... Args>
        inline void setupOrigins(AST result, OriginalNode origin, const Args&... args) {
            auto prev = nodeOrigins[origin.node];
            nodeOrigins.push(prev);
        }

        template<typename... Args>
        inline AST baseAddBranch(ASTKind kind, const Args&... args) {
            assert(kind < ASTKind::NumKinds);
            ASTWord ast;
            ast.kind = kind;
            ast.arity = computeArity(args...);
            astWords.reserveBy(ast.arity + 1);
            u32 word = astWords.size();
            astWords.pushUnchecked(ast);
            addChildren(args...);

            u32 node = this->ast.size();
            this->ast.push(word);
            return AST(this, node, word);
        }

        template<typename Origin, typename... Args>
        inline AST addBranch(ASTKind kind, Origin origin, const Args&... args) {
            AST result = baseAddBranch(kind, args...);
            setupOrigins(result, origin, args...);
            assert(!nodeScopes.size());
            assert(!nodeTypes.size());
            return result;
        }

        template<typename Origin, typename... Args>
        inline AST addBranch(ASTKind kind, Origin origin, ScopeIndex scope, const Args&... args) {
            AST result = baseAddBranch(kind, args...);
            setupOrigins(result, origin, args...);
            assert(nodeScopes.size());
            nodeScopes.push(scope);
            if (nodeTypes.size())
                nodeTypes.push(InvalidType);
            return result;
        }

        template<typename Origin, typename... Args>
        inline AST addBranch(ASTKind kind, Origin origin, ScopeIndex scope, TypeIndex type, const Args&... args) {
            AST result = baseAddBranch(kind, args...);
            setupOrigins(result, origin, args...);
            assert(nodeScopes.size());
            nodeScopes.push(scope);
            assert(nodeTypes.size());
            nodeTypes.push(type);
            return result;
        }

        inline AST replace(AST existing, AST node) {
            ast[existing.node] = ast[node.node];
            return AST(this, existing.node, ast[existing.node]);
        }

        template<typename... Args>
        inline AST replace(AST existing, ASTKind kind, const Args&... args) {
            assert(kind < ASTKind::NumKinds);
            ASTWord word;
            word.kind = kind;
            word.arity = computeArity(args...);
            astWords.reserveBy(word.arity + 1);
            u32 end = astWords.size();
            u32 index = end;
            if (word.arity <= existing.arity())
                index = ast[existing.node];
            astWords.pushUnchecked(word);
            addChildren(args...);
            if (index == ast[existing.node]) {
                memory::move(astWords.begin() + index, astWords.begin() + end, sizeof(ASTWord) * (word.arity + 1));
                astWords.shrinkBy(word.arity + 1);
            } else
                ast[existing.node] = index;
            return AST(this, existing.node, ast[existing.node]);
        }

        template<typename... Args>
        inline AST addBranchNoPos(ASTKind kind, const Args&... args) {
            return addBranch(kind, NoOrigin, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, ScopeIndex scope, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, NoOrigin, scope, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, ScopeIndex scope, TypeIndex type, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, NoOrigin, scope, type, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, origin, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, ScopeIndex scope, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, origin, scope, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, ScopeIndex scope, TypeIndex type, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, origin, scope, type, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, origin, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, ScopeIndex scope, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, origin, scope, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, ScopeIndex scope, TypeIndex type, const Args&... args) {
            assert(!ASTWord::isLeaf(kind));
            return addBranch(kind, origin, scope, type, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, Scope* scope, const Args&... args) {
            return addBranch(kind, NoOrigin, scope->index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, Scope* scope, TypeIndex type, const Args&... args) {
            return addBranch(kind, NoOrigin, scope->index, type, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, ScopeIndex scope, Type type, const Args&... args) {
            return addBranch(kind, NoOrigin, scope, type.index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, Scope* scope, Type type, const Args&... args) {
            return addBranch(kind, NoOrigin, scope->index, type.index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, Scope* scope, const Args&... args) {
            return addBranch(kind, origin, scope->index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, Scope* scope, TypeIndex type, const Args&... args) {
            return addBranch(kind, origin, scope->index, type, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, ScopeIndex scope, Type type, const Args&... args) {
            return addBranch(kind, origin, scope, type.index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, OriginalNode origin, Scope* scope, Type type, const Args&... args) {
            return addBranch(kind, origin, scope->index, type.index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, Scope* scope, const Args&... args) {
            return addBranch(kind, origin, scope->index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, Scope* scope, TypeIndex type, const Args&... args) {
            return addBranch(kind, origin, scope->index, type, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, ScopeIndex scope, Type type, const Args&... args) {
            return addBranch(kind, origin, scope, type.index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, IndexPair<u32, u32> origin, Scope* scope, Type type, const Args&... args) {
            return addBranch(kind, origin, scope->index, type.index, args...);
        }

        template<typename... Args>
        inline AST add(ASTKind kind, const Args&... args) {
            bool leaf = ASTWord::isLeaf(kind);
            if (leaf)
                return addLeaf(kind, args...);
            else
                return addBranchNoPos(kind, args...);
        }

        void addChildOrigin(const IndexedAST& ast) {
            if (ast.isLeaf()) {
                assert(ast.first == ast.last); // Not really important, but should be true for now.
                nodeOriginInfo.push({ .isIndex = 1, .index = ast.first });
            } else
                nodeOriginInfo.push({ .isIndex = 0, .index = ast.node });
        }

        template<typename T>
        void addChildOrigin(const T& t) {
            static_assert(!isSame<T, AST>, "Non-indexed AST is not allowed in initial addition.");
        }

        void addChildOrigins() {}

        template<typename T, typename... Args>
        void addChildOrigins(const T& t, const Args&... args) {
            addChildOrigin(t);
            addChildOrigins(args...);
        }

        template<typename A, typename B, typename... Args>
        inline IndexedAST addInitial(ASTKind kind, const IndexPair<A, B>& bounds, const Args&... args) {
            auto first = getFirstIndex(bounds);
            auto last = getLastIndex(bounds);
            AST ast = add(kind, { first, last }, args...);
            return ast.withOrigin(first, last);
        }

        inline AST node(NodeIndex index) {
            return AST(this, index, ast[index]);
        }

        template<TypeKind kind, typename... Args>
        inline Type type(const Args&... args) {
            return types->encode<kind>(args...);
        }

        inline AST fromOperand(ASTWord word) {
            if (word.isRef())
                return node(word.child);
            else
                return AST(this, word);
        }

        inline ClonedAST clone(AST ast) {
            if (ast.isLeaf())
                return ast;
            assert(ast.module == this);
            vec<ClonedAST, 16> nodes;
            for (AST child : ast)
                nodes.push(clone(child));
            if (nodeTypes.size())
                return add(ast.kind(), OriginalNode(ast), InvalidScope, InvalidType, nodes);
            else
                return add(ast.kind(), OriginalNode(ast), nodes);
        }

        inline IndexedAST clone(IndexedAST ast) {
            if (ast.isLeaf())
                return ast;
            assert(ast.module == this);
            vec<IndexedAST, 16> nodes;
            for (u32 i = 0; i < ast.arity(); i ++)
                nodes.push(clone(ast.indexedChild(i)));
            if (nodeTypes.size())
                return add(ast.kind(), ast.origin(), InvalidScope, InvalidType, nodes).reconstituteOrigin(ast.origin());
            else
                return add(ast.kind(), ast.origin(), nodes).reconstituteOrigin(ast.origin());
        }

        template<typename... Args>
        inline Type ptrType(const Args&... args) { return type<TypeKind::Pointer>(args...); }
        template<typename... Args>
        inline Type arrayType(const Args&... args) { return ArrayBuilder(args...).build(types); }
        template<typename... Args>
        inline Type sliceType(const Args&... args) { return type<TypeKind::Slice>(args...); }
        template<typename... Args>
        inline Type namedType(const Args&... args) { return type<TypeKind::Named>(args...); }
        inline Type structType(const StructBuilder& builder) { return type<TypeKind::Struct>(builder); }
        inline Type tupleType(const TupleBuilder& builder) { return type<TypeKind::Tuple>(builder); }
        inline Type funType(const FunctionBuilder& builder) { return type<TypeKind::Function>(builder); }
        inline Type unionType(const UnionBuilder& builder) { return type<TypeKind::Union>(builder); }
        template<typename... Args>
        inline Type structType(const Args&... args) { return type<TypeKind::Struct>(StructBuilder(types, args...)); }
        template<typename... Args>
        inline Type tupleType(const Args&... args) { return type<TypeKind::Tuple>(TupleBuilder(types, args...)); }
        template<typename... Args>
        inline Type funType(const Args&... args) { return type<TypeKind::Function>(FunctionBuilder(types, args...)); }
        template<typename... Args>
        inline Type unionType(const Args&... args) { return type<TypeKind::Union>(UnionBuilder(types, args...)); }
        inline Type varType(AST owner) { return type<TypeKind::Var>(owner.module, owner.node); }
        template<typename... Args>
        inline Type varType(const Args&... args) { return type<TypeKind::Var>(args...); }
        template<typename... Args>
        inline Type varType(AST owner, const Args&... args) { return type<TypeKind::Var>(args..., owner.module, owner.node); }
        template<typename... Args>
        inline Type rangeType(const Args&... args) { return type<TypeKind::Range>(args...); }
        template<typename... Args>
        inline Type numType(const Args&... args) { return type<TypeKind::Numeric>(args...); }
        inline Type signedType(u32 bits) { return types->signedType(bits); }
        inline Type unsignedType(u32 bits) { return types->unsignedType(bits); }

        inline Type type(TypeIndex i) { return types->get(i); }
        inline Type invalidType() { return types->invalidType(); }
        inline Type bottomType() { return types->get(Bottom); }
        inline Type voidType() { return types->get(Void); }
        inline Type boolType() { return types->get(Bool); }
        inline Type charType() { return types->get(Char); }
        inline Type stringType() { return types->get(String); }
        inline Type anyType() { return types->get(Any); }
        inline Type i8Type() { return types->get(I8); }
        inline Type i16Type() { return types->get(I16); }
        inline Type i32Type() { return types->get(I32); }
        inline Type i64Type() { return types->get(I64); }
        inline Type u8Type() { return types->get(U8); }
        inline Type u16Type() { return types->get(U16); }
        inline Type u32Type() { return types->get(U32); }
        inline Type u64Type() { return types->get(U64); }
        inline Type f32Type() { return types->get(F32); }
        inline Type f64Type() { return types->get(F64); }
        inline Type bottomNumberType() { return types->get(BottomNumber); }
        inline Type bottomFloatType() { return types->get(BottomFloat); }
        inline Type topIntegerType() { return types->get(TopInteger); }
        inline Type topNumberType() { return types->get(F64); }
        inline Type topFloatType() { return types->get(F64); }

        template<typename StringLike>
        inline Symbol sym(StringLike str) const;
        inline const_slice<i8> str(Symbol sym) const;

        inline Global addRootGlobal(VariableKind kind, TypeIndex type, Symbol name) {
            assert(this == compilation->rootModule);
            VariableInfo info;
            info.type = type;
            info.scope = VariableInfo::Global;
            info.kind = kind;
            info.decl = InvalidNode;
            info.name = name;
            globals.push(info);
            return Global(globals.size() - 1);
        }

        inline NamespaceTree* enclosingNamespace(Scope* scope) {
            if (!scope || !scope->hasNamespaceParent)
                return nullptr;
            while (scope->kind != Scope::Kind::Namespace)
                scope = scope->parent;
            return scope->module->namespaces[scope->ns]->node;
        }

        inline Global addGlobalOverload(Overloads* overloads) {
            VariableInfo info;
            info.type = InvalidType;
            info.scope = VariableInfo::Global;
            info.kind = VariableKind::OverloadedFunction;
            info.name = overloads->name;
            info.overloadsIndex = overloadIndex(overloads);
            globals.push(info);
            globalParentNamespaces.push(nullptr);
            return Global(globals.size() - 1);
        }

        inline Global addGlobalConstant(VariableKind kind, AST decl, Symbol name) {
            VariableInfo info;
            info.type = InvalidType;
            info.scope = VariableInfo::Global;
            info.kind = kind;
            info.constantIndex = globalConstants.size();
            info.name = name;
            globals.push(info);
            globalParentNamespaces.push(nullptr);

            // This is a really weird setup but I don't really want to refactor
            // it because it does work. Basically, our local constants (i.e.
            // those defined in this module) are initialized to their own
            // constant index. When we hit typechecking, we walk all the
            // constant info for the module/function, and initialize only the
            // constants that have a local origin. Otherwise, we assume their
            // value has already been populated (which should be true for
            // imports, which have already gone through typechecking).

            ConstInfo constInfo;
            constInfo.origin = decl.scope();
            constInfo.value = boxUnsigned(info.constantIndex);
            globalConstants.push(constInfo);

            return Global(globals.size() - 1);
        }

        inline Global addConstantIndirect(Scope* scope, u32 constantIndex, Symbol name) {
            VariableInfo info;
            info.type = InvalidType;
            info.scope = VariableInfo::Local;
            info.kind = VariableKind::Constant;
            info.name = name;
            if (scope->module == this) {
                assert(!scope->function);
                info.constantIndex = constantIndex;
            } else
                info.constantIndex = globalConstants.size();
            globals.push(info);
            globalParentNamespaces.push(nullptr);

            if (scope->module != this) {
                ConstInfo constInfo = (scope->function ? scope->function->constants : scope->module->globalConstants)[constantIndex];
                globalConstants.push(constInfo);
            }
            return Global(globals.size() - 1);
        }

        inline Global addGlobal(VariableKind kind, Symbol name, Scope* scope) {
            return addGlobal(kind, InvalidNode, InvalidType, name, scope);
        }

        inline Global addGlobal(VariableKind kind, TypeIndex type, Symbol name, Scope* scope) {
            return addGlobal(kind, InvalidNode, type, name, scope);
        }

        inline Global addGlobal(VariableKind kind, AST decl, Symbol name, Scope* scope) {
            return addGlobal(kind, decl.node, InvalidType, name, scope);
        }

        inline Global addGlobal(VariableKind kind, AST decl, TypeIndex type, Symbol name, Scope* scope) {
            return addGlobal(kind, decl.node, type, name, scope);
        }

        inline Global addGlobal(VariableKind kind, NodeIndex decl, TypeIndex type, Symbol name, Scope* scope) {
            VariableInfo info;
            info.kind = kind;
            info.scope = VariableInfo::Global;
            info.isImport = false;
            info.decl = decl;
            info.type = type;
            info.name = name;
            globals.push(info);
            globalParentNamespaces.push(enclosingNamespace(scope));
            return Global(globals.size() - 1);
        }

        inline ScopeIndex scopeIndex(Scope* scope) {
            if (scope->module == this)
                return scope->index;
            auto it = importedScopes.find(scope);
            if (it == importedScopes.end()) {
                importedScopes.put(scope, scopes.size());
                scopes.push(scope);
                return scopes.size() - 1;
            }
            return it->value;
        }

        inline u32 functionIndex(Function* function) {
            if (function->module == this)
                return function->index;
            auto it = importedFunctions.find(function);
            if (it == importedFunctions.end()) {
                importedFunctions.put(function, functions.size());
                functions.push(function);
                return functions.size() - 1;
            }
            return it->value;
        }

        inline u32 overloadIndex(Overloads* overload) {
            if (overload->module == this)
                return overload->index;
            auto it = importedOverloads.find(overload);
            if (it == importedOverloads.end()) {
                importedOverloads.put(overload, overloads.size());
                overloads.push(overload);
                return overloads.size() - 1;
            }
            return it->value;
        }

        inline u32 genericTypeIndex(GenericType* genericType) {
            if (genericType->module == this)
                return genericType->index;
            auto it = importedGenericTypes.find(genericType);
            if (it == importedGenericTypes.end()) {
                importedGenericTypes.put(genericType, genericTypes.size());
                genericTypes.push(genericType);
                return genericTypes.size() - 1;
            }
            return it->value;
        }

        inline Global addGlobalFunction(VariableKind kind, Function* function) {
            assert(kind == VariableKind::Function);

            // Either we are defining a local function, or we're importing a
            // function which must have already been typechecked.
            assert(function->typeIndex != InvalidType || function->module == this);

            VariableInfo info;
            info.kind = kind;
            info.scope = VariableInfo::Global;
            info.isImport = true;
            info.functionIndex = functionIndex(function);
            info.type = function->typeIndex;
            info.name = function->name;
            globals.push(info);
            globalParentNamespaces.push(nullptr);
            return Global(globals.size() - 1);
        }

        inline Global addGlobalGenericType(GenericType* genericType) {
            VariableInfo info;
            info.kind = VariableKind::GenericType;
            info.scope = VariableInfo::Global;
            info.isImport = true;
            info.genericTypeIndex = genericTypeIndex(genericType);
            info.type = InvalidType;
            info.name = genericType->name;
            globals.push(info);
            globalParentNamespaces.push(nullptr);
            return Global(globals.size() - 1);
        }

        inline Global addGlobalIndirect(ScopeIndex scope, u32 index) {
            VariableInfo info;
            info.type = InvalidType;
            info.decl = InvalidNode;
            info.kind = VariableKind::Forward;
            info.scope = VariableInfo::Global;
            info.defScope = scope;
            info.index = index;
            globals.push(info);
            globalParentNamespaces.push(enclosingNamespace(scopes[scope]));
            return Global(globals.size() - 1);
        }

        inline Global addGlobalNamespace(Namespace* ns) {
            assert(ns->module == this);

            VariableInfo info;
            info.kind = VariableKind::Namespace;
            info.scope = VariableInfo::Global;
            info.isImport = true;
            info.namespaceIndex = ns->index;
            info.type = InvalidType;
            info.name = ns->name();
            globals.push(info);
            globalParentNamespaces.push(nullptr);
            return Global(globals.size() - 1);
        }

        inline Global addTemp(TypeIndex type) {
            array<i8, 64> buf;
            Symbol name = sym(prints(buf, '_', numTemps ++));
            VariableInfo info;
            info.type = type;
            info.scope = VariableInfo::Global;
            info.kind = VariableInfo::Temp;
            info.decl = InvalidNode;
            info.name = name;
            globals.push(info);
            globalParentNamespaces.push(nullptr);
            return Global(globals.size() - 1);
        }

        inline Global addTemp() {
            return addTemp(InvalidType);
        }

        inline IndexedAST addTempNode(Function* function, TypeIndex type) {
            if (function) {
                if (function->isCoroutine) {
                    function->addTemp(type);
                    return add(ASTKind::Capture, Local(function->captures.size() - 1)).positionless();
                }
                return add(ASTKind::Local, function->addTemp(type)).positionless();
            }
            return add(ASTKind::Global, addTemp(type)).positionless();
        }

        inline IndexedAST addTempNode(Function* function, Type type) {
            return addTempNode(function, type.index);
        }

        inline IndexedAST addTempNode(Function* function) {
            if (function) {
                if (function->isCoroutine) {
                    function->addTemp();
                    return add(ASTKind::Capture, Local(function->captures.size() - 1)).positionless();
                }
                return add(ASTKind::Local, function->addTemp()).positionless();
            }
            return add(ASTKind::Global, addTemp()).positionless();
        }

        inline VariableHandle naturalize(VariableHandle handle) {
            if (!handle)
                return handle;
            if (!handle.isGlobal()) {
                assert(handle.scope->function->module == this);
                return handle;
            }
            assert(handle.isGlobal());
            Global global = naturalize(handle.scope, handle.i);
            return VariableHandle(getTopLevel().scope(), global.index).expand();
        }

        inline Global naturalize(Scope* scope, Global global) {
            Module* other = scope->module;
            if (this == other)
                return global;
            auto otherEntry = other->globals[global.index];
            if (otherEntry.kind == VariableKind::Projection)
                return addGlobalIndirect(scopeIndex(scope), global.index);
            if (otherEntry.kind == VariableKind::Function)
                return addGlobalFunction(VariableKind::Function, other->functions[otherEntry.functionIndex]);
            if (otherEntry.kind == VariableKind::OverloadedFunction)
                return addGlobalOverload(other->overloads[otherEntry.overloadsIndex]);
            if (otherEntry.kind == VariableKind::GenericType)
                return addGlobalGenericType(other->genericTypes[otherEntry.genericTypeIndex]);
            if (otherEntry.kind == VariableKind::Namespace)
                return addGlobalNamespace(other->namespaces[otherEntry.namespaceIndex]);
            if (otherEntry.kind == VariableKind::Constant)
                return addConstantIndirect(scope, otherEntry.constantIndex, otherEntry.name);
            return addGlobal(otherEntry.kind, otherEntry.type, otherEntry.name, scope);
        }

        inline VariableHandle lookup(Scope* scope, Symbol name) {
            auto result = scope->find(name);
            if (result) {
                if (result.scope->function)
                    return VariableHandle(result.scope, result.index).expand();
                return VariableHandle(result.scope, result.index).expand();
            } else
                return VariableHandle();
        }

        inline Function* addFunction(AST owner, Function* parent) {
            functions.push(new Function(this, parent, owner.node));
            functions.back()->index = functions.size() - 1;
            return functions.back();
        }

        inline Function* addFunction(AST owner, Function* parent, Symbol name) {
            functions.push(new Function(this, parent, owner.node, name));
            functions.back()->index = functions.size() - 1;
            return functions.back();
        }

        inline Overloads* addOverloads(Function* function) {
            overloads.push(new Overloads());
            overloads.back()->module = this;
            overloads.back()->index = overloads.size() - 1;
            overloads.back()->add(function);
            return overloads.back();
        }

        inline Overloads* addOverloads(Overloads* existing) {
            overloads.push(new Overloads());
            overloads.back()->module = this;
            overloads.back()->index = overloads.size() - 1;
            overloads.back()->add(existing);
            return overloads.back();
        }

        inline GenericType* addGenericType(Symbol name, AST decl, Scope* parentScope) {
            genericTypes.push(new GenericType(this, genericTypes.size(), name, decl, parentScope));
            return genericTypes.back();
        }

        inline Namespace* addNamespace(NamespaceTree* node) {
            namespaces.push(new Namespace(this, namespaces.size(), node));
            return namespaces.back();
        }

        inline Scope* addScope(ScopeKind kind, NodeIndex owner, Scope* parent) {
            scopes.push(new Scope(kind, this, parent, owner, scopes.size()));
            return scopes.back();
        }

        inline Scope* addScope(ScopeKind kind, NodeIndex owner, Scope* parent, Function* function) {
            scopes.push(new Scope(kind, this, function, parent, owner, scopes.size()));
            return scopes.back();
        }

        void print(Compilation* compilation) override;
        void printScopes(Compilation* compilation);
        void printScope(Scope* scope);
        void printScope(Compilation* compilation, Scope* scope, const vec<vec<Scope*>>& children, u32 indent);
        u64 reportSize() override;

        vec<IndexedAST, 32>* tempTopLevel = nullptr; // Used only in aggressive validation.
        void setTempTopLevel(vec<IndexedAST, 32>& topLevel);
        void validateAggressively();
        void validateAggressively(AST ast);
        bool shouldValidate = false;

        inline const_slice<Token> ensureTokens() {
            if (!tokens)
                tokens = lex(compilation, source);
            return tokens;
        }
    };

    inline const VariableInfo& ModuleOrFunction::varInfo(u32 var) const {
        if (isModule())
            return module()->globals[var];
        return function()->locals[var];
    }

    inline VariableInfo& ModuleOrFunction::varInfo(u32 var) {
        if (isModule())
            return module()->globals[var];
        return function()->locals[var];
    }

    template<typename Func>
    void Namespace::forEachDefinition(Func&& func) {
        for (Scope* scope : constituentScopes) for (const auto& [k, v] : scope->entries) {
            const auto& info = scope->function ? scope->function->locals[v] : scope->module->globals[v];
            if (info.kind == VariableInfo::Forward || info.kind == VariableInfo::Capture) {
                Scope* realScope = scope->module->scopes[info.defScope];
                const auto& actualInfo = realScope->function ? realScope->function->locals[info.index] : realScope->module->globals[info.index];
                func(realScope->module, realScope->function, realScope, actualInfo, info.index);
            } else
                func(scope->module, scope->function, scope, info, v);
        }
        for (Namespace* parent : parents)
            parent->forEachDefinition(func);
    }

    template<typename StringLike>
    inline Symbol Module::sym(StringLike str) const {
        return compilation->sym(str);
    }

    inline const_slice<i8> Module::str(Symbol sym) const {
        return compilation->str(sym);
    }

    // Function Methods

    inline Module::Module(Compilation* compilation_in, Artifact* artifact_in, const_slice<i8> source_in, vec<u32>&& lineOffsets_in):
        ArtifactData(artifact_in), compilation(compilation_in), types(compilation->types), source(source_in), lineOffsets(lineOffsets_in),
        name(artifact ? artifact->name : compilation->sym("<root>")) {}

    inline Local Function::addTemp(TypeIndex type) {
        array<i8, 64> buf;
        Symbol name = module->sym(prints(buf, '_', numTemps ++));
        VariableInfo info;
        if (isCoroutine) {
            info.type = type;
            info.scope = VariableInfo::Local;
            info.kind = VariableInfo::State;
            info.decl = InvalidNode;
            info.name = name;
            locals.push(info);
            captures.push({ .index = locals.size() - 1, .type = type, .byRef = false, .isState = true });
        } else {
            info.type = type;
            info.scope = VariableInfo::Local;
            info.kind = VariableInfo::Temp;
            info.decl = InvalidNode;
            info.name = name;
            locals.push(info);
        }
        return Local(locals.size() - 1);
    }

    inline Local Function::addConstantIndirect(Scope* scope, u32 constantIndex, Symbol name) {
        VariableInfo info;
        info.type = InvalidType;
        info.scope = VariableInfo::Local;
        info.kind = VariableKind::Constant;
        info.name = name;
        if (scope->function == this) {
            assert(scope->module == module);
            info.constantIndex = constantIndex;
        } else
            info.constantIndex = constants.size();
        locals.push(info);

        ConstInfo constInfo = (scope->function ? scope->function->constants : scope->module->globalConstants)[constantIndex];
        constants.push(constInfo);
        return Local(locals.size() - 1);
    }

    inline Type Function::type() const {
        assert(typeIndex != InvalidType);
        return compilation->types->get(typeIndex);
    }

    inline Function::Function(Compilation* compilation_in, TypeIndex type_in, Symbol name_in, bool isGeneric_in, Intrinsic intrinsic_in):
        compilation(compilation_in), module(nullptr), parent(nullptr), decl(InvalidNode), typeIndex(type_in), name(name_in), isConst(false), isGeneric(isGeneric_in), intrinsic(intrinsic_in) {
        globalIndex = compilation->numFunctions ++;
        if (name == InvalidSymbol)
            anonymousIndex = module->compilation->numAnonymousFunctions ++;
    }

    inline void Function::markCaptureByRef(u32 capture) {
        if (captures[capture].isState)
            return;
        captures[capture].byRef = true;
        const auto& info = locals[captures[capture].index];
        if (info.expand(module).kind == VariableKind::Capture) {
            Scope* defScope = module->scopes[info.defScope];
            Function* parent = defScope->function;
            for (u32 i = 0; i < parent->captures.size(); i ++) if (parent->captures[i].index == info.index) {
                parent->markCaptureByRef(i);
                return;
            }
            unreachable("Couldn't find captured variable in parent function.");
        }
    }

    inline bool isIdentifier(AST ast) {
        return ast.kind() == ASTKind::Ident || ast.kind() == ASTKind::Literal;
    }

    inline bool isLoop(AST ast) {
        switch (ast.kind()) {
            case ASTKind::For:
            case ASTKind::SplatForExpr:
            case ASTKind::ForExpr:
            case ASTKind::While:
                return true;
            default:
                return false;
        }
    }

    inline Function::Function(Module* module_in, Function* parent_in, NodeIndex decl_in):
        compilation(module_in->compilation), module(module_in), parent(parent_in), decl(decl_in) {
        AST nameNode = module->node(decl).child(1);
        if (nameNode.kind() == ASTKind::GetField)
            nameNode = nameNode.child(1);
        if (isIdentifier(nameNode))
            name = nameNode.symbol();
        else {
            name = InvalidSymbol;
            anonymousIndex = module->compilation->numAnonymousFunctions ++;
        }
        isConst = module->node(decl).kind() == ASTKind::ConstFunDecl;
        globalIndex = module->compilation->numFunctions ++;
    }

    inline Function::Function(Module* module_in, Function* parent_in, NodeIndex decl_in, Symbol name_in):
        compilation(module_in->compilation), module(module_in), parent(parent_in), decl(decl_in), name(name_in) {
        isConst = module->node(decl).kind() == ASTKind::ConstFunDecl;
        if (name == InvalidSymbol)
            anonymousIndex = module->compilation->numAnonymousFunctions ++;
        globalIndex = module->compilation->numFunctions ++;
    }

    inline Local Function::addLocalFunction(VariableKind kind, Function* function) {
        assert(kind == VariableKind::Function);

        // Either we are defining a local function, or we're importing a
        // function which must have already been typechecked.
        assert(function->typeIndex != InvalidType || function->module == module);

        VariableInfo info;
        info.kind = kind;
        info.scope = VariableInfo::Local;
        info.isImport = true;
        info.functionIndex = module->functionIndex(function);
        info.type = function->typeIndex;
        info.name = function->name;
        locals.push(info);
        return Local(locals.size() - 1);
    }

    inline Local Function::addLocalOverload(Overloads* overloads) {
        VariableInfo info;
        info.type = InvalidType;
        info.scope = VariableInfo::Local;
        info.kind = VariableKind::OverloadedFunction;
        info.name = overloads->name;
        info.overloadsIndex = module->overloadIndex(overloads);
        locals.push(info);
        return Local(locals.size() - 1);
    }

    inline Local Function::addLocalNamespace(Namespace* ns) {
        assert(ns->module == module);

        VariableInfo info;
        info.kind = VariableKind::Namespace;
        info.scope = VariableInfo::Local;
        info.isImport = true;
        info.namespaceIndex = ns->index;
        info.type = InvalidType;
        info.name = ns->name();
        locals.push(info);
        return Local(locals.size() - 1);
    }

    inline Local Function::addLocalGenericType(GenericType* genericType) {
        assert(genericType->module == module);

        VariableInfo info;
        info.kind = VariableKind::GenericType;
        info.scope = VariableInfo::Local;
        info.isImport = true;
        info.genericTypeIndex = module->genericTypeIndex(genericType);
        info.type = InvalidType;
        info.name = genericType->name;
        locals.push(info);
        return Local(locals.size() - 1);
    }

    // AST Methods

    inline AST AST::Iterator::operator*() const {
        auto n = module->astWords[word];
        if (n.isRef())
            return AST(module, n.child, module->ast[n.child]);
        else
            return AST(module, n);
    }

    inline ASTWord& AST::firstWord() {
        return nthWord(0);
    }

    inline ASTWord AST::firstWord() const {
        return nthWord(0);
    }

    inline ASTWord& AST::nthWord(u32 i) {
        if (node == InvalidNode) {
            assert(i == 0);
            return word;
        }
        return module->astWords[word.bits + i];
    }

    inline ASTWord AST::nthWord(u32 i) const {
        if (node == InvalidNode) {
            assert(i == 0);
            return word;
        }
        return module->astWords[word.bits + i];
    }

    inline ASTWord& AST::refWord(u32 i) {
        return nthWord(i + 1);
    }

    inline ASTWord AST::refWord(u32 i) const {
        return nthWord(i + 1);
    }

    inline ASTWord AST::asOperand() const {
        if (isLeaf())
            return word;
        else
            return ASTWord::makeRefOf(node);
    }

    inline ASTKind AST::kind() const {
        return firstWord().kind;
    }

    inline void AST::setKind(ASTKind kind) {
        firstWord().kind = kind;
    }

    inline void AST::setArity(u32 newArity) {
        firstWord().arity = newArity;
    }

    inline u32 AST::arity() const {
        return firstWord().arity;
    }

    inline void AST::removeChild(u32 i) {
        assert(i < arity());
        for (u32 k = i; k < arity() - 1; k ++)
            nthWord(k) = nthWord(k + 1);
        firstWord().arity --;
    }

    inline void AST::trimChildrenTo(u32 newArity) {
        assert(newArity <= arity());
        firstWord().arity = newArity;
    }

    inline i64 AST::intConst() const {
        assert(kind() == ASTKind::Int);
        return module->valueOf(firstWord()).intConst;
    }

    inline u64 AST::uintConst() const {
        assert(kind() == ASTKind::Unsigned || kind() == ASTKind::Hole);
        return module->valueOf(firstWord()).intConst;
    }

    inline u32 AST::fieldId() const {
        assert(kind() == ASTKind::Field);
        if (firstWord().isInline)
            return firstWord().inlineUnsigned;
        else
            return module->constantList[firstWord().constantIndex].uintConst;
    }

    inline u32 AST::constId() const {
        assert(kind() == ASTKind::Const || kind() == ASTKind::GlobalConst);
        if (firstWord().isInline)
            return firstWord().inlineUnsigned;
        else
            return module->constantList[firstWord().constantIndex].uintConst;
    }

    inline Function* AST::resolvedFunction() const {
        assert(kind() == ASTKind::ResolvedFunction);
        Function* result;
        if LIKELY(firstWord().isInline)
            result = module->functions[firstWord().inlineUnsigned];
        else
            result = module->functions[module->constantList[firstWord().constantIndex].uintConst];
        if UNLIKELY(result->isInstantiation && result->forward) {
            result = result->forward;
            AST* ptr = const_cast<AST*>(this);
            ptr->setResolvedFunction(result);
        }
        return result;
    }

    inline Overloads* AST::resolvedOverloads() const {
        assert(kind() == ASTKind::ResolvedOverloads);
        if LIKELY(firstWord().isInline)
            return module->overloads[firstWord().inlineUnsigned];
        else
            return module->overloads[module->constantList[firstWord().constantIndex].uintConst];
    }

    inline Namespace* AST::resolvedNamespace() const {
        assert(kind() == ASTKind::ResolvedNamespace);
        if LIKELY(firstWord().isInline)
            return module->namespaces[firstWord().inlineUnsigned];
        else
            return module->namespaces[module->constantList[firstWord().constantIndex].uintConst];
    }

    inline GenericType* AST::genericType() const {
        assert(kind() == ASTKind::ResolvedGenericType);
        if LIKELY(firstWord().isInline)
            return module->genericTypes[firstWord().inlineUnsigned];
        else
            return module->genericTypes[module->constantList[firstWord().constantIndex].uintConst];
    }

    inline f64 AST::floatConst() const {
        assert(kind() == ASTKind::Float);
        return module->valueOf(firstWord()).floatConst;
    }

    inline Symbol AST::stringConst() const {
        assert(kind() == ASTKind::String);
        return symbol();
    }

    inline bool AST::boolConst() const {
        assert(kind() == ASTKind::Bool);
        return module->valueOf(firstWord()).boolConst;
    }

    inline u32 AST::charConst() const {
        assert(kind() == ASTKind::Char);
        return module->valueOf(firstWord()).charConst;
    }

    inline void AST::setIntConst(i64 i) {
        auto intern = module->tryIntern(Constant::IntConst(i));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setUintConst(u64 i) {
        auto intern = module->tryIntern(Constant::UnsignedConst(i));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setConstId(u32 i) {
        auto intern = module->tryIntern(Constant::UnsignedConst(i));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setFieldId(u32 i) {
        auto intern = module->tryIntern(Constant::UnsignedConst(i));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setResolvedFunction(Function* function) {
        auto intern = module->tryIntern(Constant::UnsignedConst(module->functionIndex(function)));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setResolvedOverloads(Overloads* overloads) {
        auto intern = module->tryIntern(Constant::UnsignedConst(module->overloadIndex(overloads)));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setResolvedNamespace(Namespace* ns) {
        assert(ns->module == module);
        auto intern = module->tryIntern(Constant::UnsignedConst(ns->index));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setGenericType(GenericType* genericType) {
        auto intern = module->tryIntern(Constant::UnsignedConst(genericType->index));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineSigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setFloatConst(f64 f) {
        auto intern = module->tryIntern(Constant::FloatConst(f));
        if (intern.canIntern)
            firstWord().isInline = true, firstWord().inlineUnsigned = intern.payload;
        else
            firstWord().isInline = false, firstWord().constantIndex = intern.payload;
    }

    inline void AST::setStringConst(Symbol string) {
        auto intern = module->tryIntern(Constant::StringConst(string));
        assert(intern.canIntern);
        assert(string.symbol < (1u << ASTWord::PayloadBits));
        firstWord().symbol = string.symbol;
    }

    inline void AST::setBoolConst(bool b) {
        auto intern = module->tryIntern(Constant::BoolConst(b));
        assert(intern.canIntern);
        firstWord().inlineUnsigned = intern.payload;
    }

    inline void AST::setCharConst(u32 c) {
        auto intern = module->tryIntern(Constant::CharConst(c));
        assert(intern.canIntern);
        firstWord().inlineUnsigned = intern.payload;
    }

    inline Symbol AST::symbol() const {
        return firstWord().symbol;
    }

    inline void AST::setSymbol(Symbol s) {
        assert(s.symbol < (1u << ASTWord::PayloadBits));
        firstWord().symbol = s.symbol;
    }

    inline u32 AST::variable() const {
        return firstWord().id;
    }

    inline Function* AST::function() const {
        assert(!isLeaf());
        return scope()->function;
    }

    inline bool AST::isLocal() const {
        return (u32)kind() <= ASTKind::LastLocal;
    }

    inline bool AST::isGlobal() const {
        return (u32)kind() > ASTKind::LastLocal && (u32)kind() <= ASTKind::LastGlobal;
    }

    inline bool AST::isVariable() const {
        return (u32)kind() <= ASTKind::LastGlobal;
    }

    inline bool AST::missing() const {
        return kind() == ASTKind::Missing;
    }

    inline const VariableInfo& AST::varInfo() const {
        assert(!isLocal());
        const auto& info = module->globals[variable()];
        if (info.kind == VariableKind::Forward || info.kind == VariableKind::Capture) {
            const Scope* scope = module->scopes[info.defScope];
            return scope->isGlobal() ? module->globals[info.index] : scope->function->locals[info.index];
        }
        return info;
    }

    inline VariableInfo& AST::varInfo() {
        assert(!isLocal());
        auto& info = module->globals[variable()];
        if (info.kind == VariableKind::Forward || info.kind == VariableKind::Capture) {
            Scope* scope = module->scopes[info.defScope];
            return scope->isGlobal() ? module->globals[info.index] : scope->function->locals[info.index];
        }
        return info;
    }

    inline const VariableInfo& AST::varInfo(Function* function) const {
        if (isGlobal())
            return this->varInfo();
        const auto& info = function->locals[variable()];
        if (info.kind == VariableKind::Forward || info.kind == VariableKind::Capture) {
            Scope* scope = module->scopes[info.defScope];
            return scope->isGlobal() ? module->globals[info.index] : scope->function->locals[info.index];
        }
        return info;
    }

    inline VariableInfo& AST::varInfo(Function* function) {
        if (isGlobal())
            return this->varInfo();
        auto& info = function->locals[variable()];
        if (info.kind == VariableKind::Forward || info.kind == VariableKind::Capture) {
            Scope* scope = module->scopes[info.defScope];
            return scope->isGlobal() ? module->globals[info.index] : scope->function->locals[info.index];
        }
        return info;
    }

    inline void AST::setVariable(u32 s) {
        assert(s < (1u << ASTWord::PayloadBits));
        firstWord().id = s;
    }

    inline AST AST::child(u32 i) const {
        assert(i < arity());
        auto n = nthWord(i + HeaderSlots);
        if (n.isRef())
            return AST(module, n.child, module->ast[n.child]);
        else
            return AST(module, n);
    }

    inline IndexedAST AST::indexedChild(u32 i) const {
        assert(i < arity());
        auto p = &module->nodeOriginInfo[module->nodeOrigins[node]];
        auto o = p[2 + i];
        if (!o.isIndex)
            return child(i).reconstituteOrigin(origin());
        else
            return child(i).withOrigin(o.index);
    }

    inline void AST::setChild(u32 i, AST child) {
        assert(i < arity());
        if (child.isLeaf())
            nthWord(i + HeaderSlots) = child.word;
        else
            nthWord(i + HeaderSlots).makeRef(child.node);
    }

    inline Scope* AST::scope() const {
        assert(!isLeaf());
        return module->scopes[module->nodeScopes[node]];
    }

    inline void AST::setScope(Scope* scope) {
        assert(!isLeaf());
        module->nodeScopes[node] = scope->index;
    }

    inline TypeIndex AST::typeIndex() const {
        assert(!isLeaf());
        return module->nodeTypes[node];
    }

    inline TypeIndex AST::typeIndex(Function* function) const {
        if (isVariable()) {
            if LIKELY(isLocal())
                return varInfo(function).type;
            else
                return varInfo().type;
        } else {
            assert(!isLeaf());
            return typeIndex();
        }
    }

    inline TypeIndex AST::typeIndex(Module* module) const {
        if (isVariable()) {
            assert(isGlobal());
            return varInfo().type;
        } else {
            assert(!isLeaf());
            return typeIndex();
        }
    }

    inline IndexPair<u32, u32> AST::origin() const {
        assert(!isLeaf());
        auto info = &module->nodeOriginInfo[module->nodeOrigins[node]];
        return { info[0].index, info[1].index };
    }

    inline IndexPair<u32, u32> AST::childOrigin(u32 i) const {
        assert(!isLeaf());
        AST ast = child(i);
        auto info = &module->nodeOriginInfo[module->nodeOrigins[node]];
        auto o = info[2 + i];
        if (o.isIndex)
            return { info[2 + i].index, info[2 + i].index };
        if (!ast.isLeaf())
            return ast.origin();
        return origin();
    }

    inline IndexPair<u32, u32> ChangePosition::origin() const {
        return ast.childOrigin(child);
    }

    inline void ChangePosition::replaceWith(AST node) {
        if (child == -1) {
            assert(!ast.isLeaf());
            ast.module->replace(ast, node);
            return;
        }
        ast.setChild(child, node);
    }

    struct Snippet {
        Module* module;
        IndexPair<u32, u32> origin;
    };

    inline Snippet snippet(AST ast) {
        assert(!ast.isLeaf());
        return { ast.module, ast.origin() };
    }

    inline Snippet snippet(IndexedAST ast) {
        return { ast.module, { ast.first, ast.last } };
    }

    inline Snippet snippet(AST ast, u32 i) {
        assert(!ast.isLeaf());
        return { ast.module, ast.childOrigin(i) };
    }

    inline Snippet snippet(ChangePosition pos) {
        return snippet(pos.ast, pos.child);
    }

    inline Snippet snippet(Module* module, IndexPair<u32, u32> origin) {
        return { module, origin };
    }

    inline Type AST::type() const {
        return module->type(typeIndex());
    }

    inline Type AST::type(Function* function) const {
        if (!function)
            return type(module);
        return function->module->type(typeIndex(function));
    }

    inline Type AST::type(Module* module) const {
        return module->type(typeIndex(module));
    }

    inline void AST::setType(TypeIndex t) {
        assert(!isLeaf());
        module->nodeTypes[node] = t;
    }

    inline void AST::setType(Type t) {
        setType(t.index);
    }

    template<typename... Args>
    inline void AST::replace(ASTKind kind, const Args&... args) {
        module->replace(*this, kind, args...);
    }

    inline const VariableInfo& VariableHandle::info() const {
        assert(kind() != VariableKind::Forward && kind() != VariableKind::Capture);
        return isGlobal() ? scope->module->globals[i] : scope->function->locals[i];
    }

    inline VariableHandle VariableHandle::expand() const {
        if (kind() == VariableKind::Forward || kind() == VariableKind::Capture) {
            const auto& info = isGlobal() ? scope->module->globals[i] : scope->function->locals[i];
            Scope* originalScope = isGlobal() ? scope->module->scopes[info.defScope] : scope->function->module->scopes[info.defScope];
            return VariableHandle(originalScope, info.index);
        }
        return *this;
    }

    inline VariableKind VariableHandle::kind() const {
        if (isGlobal())
            return scope->module->globals[i].kind;
        return scope->function->locals[i].kind;
    }

    inline void VariableHandle::setKind(VariableKind kind) {
        if (isGlobal())
            scope->module->globals[i].kind = kind;
        else
            scope->function->locals[i].kind = kind;
    }

    inline void VariableHandle::setGenericType(GenericType* generic) {
        auto& info = isGlobal() ? scope->module->globals[i] : scope->function->locals[i];
        info.isImport = true;
        info.genericTypeIndex = scope->module->genericTypeIndex(generic);
        info.name = generic->name;
    }

    inline TypeIndex VariableHandle::type() const {
        if (isGlobal())
            return scope->module->globals[i].type;
        return scope->function->locals[i].type;
    }

    inline void VariableHandle::setType(Type type) {
        setType(type.index);
    }

    inline void VariableHandle::setType(TypeIndex type) {
        if (isGlobal())
            scope->module->globals[i].type = type;
        else
            scope->function->locals[i].type = type;
    }

    inline Symbol VariableHandle::name() const {
        if (isGlobal())
            return scope->module->globals[i].name;
        return scope->function->locals[i].name;
    }

    inline bool VariableHandle::hasDecl() const {
        const auto& info = isGlobal() ? scope->module->globals[i] : scope->function->locals[i];
        return !info.isImport && info.decl != InvalidNode;
    }

    inline AST VariableHandle::decl() const {
        assert(hasDecl());
        return scope->module->node((isGlobal() ? scope->module->globals[i] : scope->function->locals[i]).decl);
    }

    enum MayInstantiateTag {
        ForbidInstantiation,
        MayInstantiate
    };

    bool isTypeExpression(AST, MayInstantiateTag);

    inline bool isGenericTypeExpression(AST ast) {
        switch (ast.kind()) {
            case ASTKind::ResolvedGenericType:
            case ASTKind::Projection:
                return true;
            default:
                return false;
        }
    }

    inline AST VarType::owner() const {
        return module()->node(this->ownerIndex());
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_tree_to(IO io, AST parent, const AST& ast, u32 indentAmount, bool allowMultiline, i32 remainingDepth) {
        auto indent = [&](u32 amount) {
            while (amount --)
                io = format(io, ' ');
        };
        auto typeColor = ast.kind() == ASTKind::ResolvedGenericType ? BLUE : (isTypeExpression(ast, ForbidInstantiation) ? CYAN : GREEN);
        auto typeReset = RESET;
        bool isDOT = config::printTypeConstraintsAsDOT || config::jasmineASTComments || config::noColors;
        if (isDOT)
            typeColor = typeReset = "";
        bool shouldPrintType = ast.module->nodeTypes.size();

        if ((remainingDepth == 0 && !ast.isLeaf())
            || (remainingDepth >= 0 && (ast.kind() == ASTKind::Do || ast.kind() == ASTKind::TopLevel)))
            return format(io, '(', AST_NAMES_SYMBOLIC[(u32)ast.kind()], " ...)");
        else if (remainingDepth > 0)
            remainingDepth -= 1;

        auto kind = ast.kind();
        Module* module = ast.module;
        if (ASTWord::isLeaf(kind)) switch (kind) {
            case ASTKind::Int:
                return format(io, ast.intConst());
            case ASTKind::Unsigned:
                return format(io, ast.uintConst());
            case ASTKind::Float:
                return format(io, ast.floatConst());
            case ASTKind::String:
                return format(io, '"', ast.module->str(ast.stringConst()), '"');
            case ASTKind::Bool:
                return format(io, ast.boolConst() ? "true" : "false");
            case ASTKind::Char:
                return format(io, rune(ast.charConst()));
            case ASTKind::Uninit:
                return format(io, "uninit");
            case ASTKind::Ident:
                return format(io, module->str(ast.symbol()));
            case ASTKind::Literal:
                return format(io, '`', module->str(ast.symbol()), '`');
            case ASTKind::Local:
            case ASTKind::Typename:
                io = format(io, module->str(ast.varInfo(parent.scope()->function).name));
                if (shouldPrintType)
                    io = format(io, typeColor, ":", module->type(ast.varInfo(parent.scope()->function).type), typeReset);
                return io;
            case ASTKind::Capture: {
                auto capture = parent.scope()->function->captures[ast.variable()];
                auto index = capture.index;
                const auto* info = &parent.scope()->function->locals[index].expand(module);
                while (info->kind == VariableKind::Capture)
                    info = &info->expand(module);
                io = format(io, capture.byRef ? "^&" : "^", module->str(info->name), '/', ast.variable());
                if (shouldPrintType)
                    io = format(io, typeColor, ":", module->type(capture.type), typeReset);
                return io;
            }
            case ASTKind::Global:
            case ASTKind::GlobalTypename:
                io = format(io, module->str(ast.varInfo().name));
                if (shouldPrintType)
                    io = format(io, typeColor, ":", module->type(ast.varInfo().type), typeReset);
                return io;
            case ASTKind::Field:
                return format(io, ".", ast.fieldId());
            case ASTKind::Const:
            case ASTKind::GlobalConst:
                return format(io, "const#", ast.constId());
            case ASTKind::Hole:
                return format(io, '?', ast.uintConst());
            case ASTKind::ResolvedFunction:
                io = format(io, ast.resolvedFunction(), '/', ast.module->functionIndex(ast.resolvedFunction()));
                if (shouldPrintType && ast.resolvedFunction()->typeIndex != InvalidType)
                    io = format(io, typeColor, ":", ast.resolvedFunction()->type(), typeReset);
                return io;
            case ASTKind::ResolvedOverloads: {
                io = format(io, ast.module->str(ast.resolvedOverloads()->name), "?", ast.module->overloadIndex(ast.resolvedOverloads()));
                return io;
            }
            case ASTKind::ResolvedNamespace:
                io = format(io, module->str(ast.resolvedNamespace()->name()));
                return io;
            case ASTKind::ResolvedGenericType:
                io = format(io, module->str(ast.genericType()->name));
                if (shouldPrintType)
                    io = format(io, typeColor, ":", module->str(ast.genericType()->name), typeReset);
                return io;
            case ASTKind::Wildcard:
                return format(io, "...");
            case ASTKind::Error:
                return format(io, "#error");
            case ASTKind::Missing:
                return format(io, "?");
            case ASTKind::AnyType:
                return format(io, "any");
            default:
                unreachable("Unimplemented formatting for leaf AST node ", AST_NAMES_UPPER[(u32)kind]);
        } else switch (ast.kind()) {
            case ASTKind::TopLevel:
            case ASTKind::Do:
            case ASTKind::If:
            case ASTKind::IfElse:
            case ASTKind::While:
            case ASTKind::For:
            case ASTKind::Match:
            case ASTKind::Case:
            case ASTKind::StructDecl:
            case ASTKind::UnionDecl:
            case ASTKind::StructCaseDecl:
            case ASTKind::UnionCaseDecl:
            case ASTKind::FunDecl:
            case ASTKind::ConstFunDecl:
            case ASTKind::GenericFunDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl:
            case ASTKind::GenericNamedDecl: {
                io = format(io, '(', AST_NAMES_SYMBOLIC[(u32)kind]);
                if (ast.arity() == 0)
                    return format(io, ')');
                else
                    io = format(io, ' ');

                u32 newIndent = cstring(AST_NAMES_SYMBOLIC[(u32)kind]).size() + 2 + indentAmount;
                for (u32 i : indices(ast)) {
                    io = format_tree_to(io, ast, ast.child(i), newIndent, allowMultiline, remainingDepth);
                    if (allowMultiline && i < ast.arity() - 1) {
                        io = format(io, '\n');
                        indent(newIndent);
                    } else if (!allowMultiline && i < ast.arity() - 1)
                        io = format(io, ' ');
                }
                io = format(io, ')');
                return io;
            }
            default:
                io = format(io, '(', AST_NAMES_SYMBOLIC[(u32)kind]);
                for (AST child : ast) {
                    io = format(io, ' ');
                    io = format_tree_to(io, ast, child, indentAmount, allowMultiline, remainingDepth);
                }
                io = format(io, ')');
                if (shouldPrintType && ast.typeIndex() != InvalidType)
                    io = format(io, typeColor, ":", ast.type(), typeReset);
                return io;
        }
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const AST& ast) {
        return format_tree_to(io, AST(), ast, 0, false, -1);
    }

    struct ASTWithParent {
        const AST& parent;
        const AST& ast;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const ASTWithParent& ast) {
        return format_tree_to(io, ast.parent, ast.ast, 0, false, -1);
    }

    struct ASTWithDepth {
        const AST& ast;
        i32 maxDepth;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const ASTWithDepth& ast) {
        return format_tree_to(io, AST(), ast.ast, 0, false, ast.maxDepth);
    }

    struct ASTWithDepthAndParent {
        const AST& parent;
        const AST& ast;
        i32 maxDepth;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const ASTWithDepthAndParent& ast) {
        return format_tree_to(io, ast.parent, ast.ast, 0, false, ast.maxDepth);
    }

    struct Multiline {
        const AST& ast;

        inline Multiline(const AST& ast_in): ast(ast_in) {}
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const Multiline& ast) {
        return format_tree_to(io, AST(), ast.ast, 0, true, -1);
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, Function* const& func) {
        if (func->name == InvalidSymbol)
            return format(io, "<fun", func->anonymousIndex, '>');
        return format(io, func->compilation->str(func->name));
    }

    struct ASTWithPos {
        const AST& ast;

        inline ASTWithPos(const AST& ast_in): ast(ast_in) {}
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const ASTWithPos& ast) {
        io = format_tree_to(io, AST(), ast.ast, 0, true, -1);
        return io;
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const Snippet& snippet) {
        Module* module = snippet.module;
        auto tokens = module->ensureTokens();
        auto source = module->getSource();
        auto lines = module->getLineOffsets();
        maybe<Pos> start, end;
        if (snippet.origin.first < tokens.size())
            start = some<Pos>(tokens[snippet.origin.first].pos);
        if (snippet.origin.second < tokens.size()) {
            end = some<Pos>(tokens[snippet.origin.second].pos);
            end->column += module->str(tokens[snippet.origin.second].token).size();
        }
        assert(start && end);
        assert(source);
        const_slice<i8> line;
        if (start->line == lines->size() - 1)
            line = source->drop(lines->last());
        else {
            u32 firstOffset = (*lines)[start->line];
            u32 lastOffset = (*lines)[start->line + 1];
            line = (*source)[{ firstOffset, lastOffset }];
        }
        line = line.drop(start->column);
        line = line.take(end->column - start->column);
        return format(io, line);
    }

    inline Note::Note(ArtifactData* module_in, AST node_in, const_slice<i8> message_in):
        module(module_in), node(node_in.node), child(-1), message(message_in), isNode(true), isPos(false) {}

    inline Note::Note(ArtifactData* module_in, AST node_in, own_slice<i8>&& message_in):
        module(module_in), node(node_in.node), child(-1), message(move(message_in)), isNode(true), isPos(false) {}

    template<typename... Args>
    inline Note::Note(ArtifactData* module_in, AST node_in, const Args&... args):
        Note(module_in, node_in, tostring(args...)) {}

    inline Note::Note(ArtifactData* module_in, ChangePosition node_in, const_slice<i8> message_in):
        module(module_in), node(node_in.ast.node), child(node_in.child), message(message_in), isNode(true), isPos(false) {}

    inline Note::Note(ArtifactData* module_in, ChangePosition node_in, own_slice<i8>&& message_in):
        module(module_in), node(node_in.ast.node), child(node_in.child), message(move(message_in)), isNode(true), isPos(false) {}

    template<typename... Args>
    inline Note::Note(ArtifactData* module_in, ChangePosition node_in, const Args&... args):
        Note(module_in, node_in, tostring(args...)) {}

    inline IndexPair<u32, u32> getOrigin(IndexedAST ast) {
        return { ast.first, ast.last };
    }

    inline Error::Error(ArtifactData* module_in, AST node_in, const_slice<i8> message_in):
        Note(module_in, node_in, message_in), next(nullptr) {}

    inline Error::Error(ArtifactData* module_in, AST node_in, own_slice<i8>&& message_in):
        Note(module_in, node_in, move(message_in)), next(nullptr) {}

    template<typename... Args>
    inline Error::Error(ArtifactData* module_in, AST node_in, const Args&... args):
        Error(module_in, node_in, tostring(args...)) {}

    inline Error::Error(ArtifactData* module_in, ChangePosition node_in, const_slice<i8> message_in):
        Note(module_in, node_in, message_in), next(nullptr) {}

    inline Error::Error(ArtifactData* module_in, ChangePosition node_in, own_slice<i8>&& message_in):
        Note(module_in, node_in, move(message_in)), next(nullptr) {}

    template<typename... Args>
    inline Error::Error(ArtifactData* module_in, ChangePosition node_in, const Args&... args):
        Error(module_in, node_in, tostring(args...)) {}

    template<typename... Args>
    inline Error& error(ArtifactData* module, AST ast, const Args&... args) {
        Error* error = new Error(module, ast, args...);
        module->addError(error);
        if UNLIKELY(config::reportErrorsImmediately)
            reportErrorsAndExit(module);
        return *error;
    }

    template<typename... Args>
    inline Error& Error::note(ArtifactData* module, AST ast, const Args&... args) {
        notes.push(new Note(module, ast, args...));
        return *this;
    }

    template<typename... Args>
    inline Error& error(ArtifactData* module, ChangePosition ast, const Args&... args) {
        Error* error = new Error(module, ast, args...);
        module->addError(error);
        if UNLIKELY(config::reportErrorsImmediately)
            reportErrorsAndExit(module);
        return *error;
    }

    template<typename... Args>
    inline Error& Error::note(ArtifactData* module, ChangePosition ast, const Args&... args) {
        notes.push(new Note(module, ast, args...));
        return *this;
    }
}

#endif