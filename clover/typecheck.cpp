#include "clover/typecheck.h"
#include "clover/ast.h"
#include "clover/compilation.h"
#include "clover/resolve.h"
#include "clover/interp.h"
#include "clover/type.h"
#include "clover/value.h"
#include "util/config.h"

namespace clover {

    /*
     * Type checking
     * -------------
     *
     * In Clover, we adopt a two-phase approach to typechecking. It's similar
     * in some ways to a bidirectional checker, but we turn each direction into
     * a pass of its own.
     *
     * First, the inference or evaluation phase. This is a traversal of the AST
     * that assigns a plausible type to every node, with the aim of figuring
     * out what we know about the type of each value. Since we can't rely on
     * types being concrete, we generally leave a lot of placeholders, in the
     * form of type variables, hoping to infer reasonable types for them based
     * on usage. It's also legal to use types that aren't legal at runtime for
     * unification purposes, such as integers with non-native bit widths
     * (i.e. u23 or i5). Despite being generally conservative, it's possible to
     * discover type errors in the inference phase, specifically when two type
     * constraints prove to be incompatible. After inference, we expect every
     * node to have a valid type.
     *
     * Next, the checking phase. In this phase, we take the best-guess type
     * assignments from the inference phase, and make them concrete. For each
     * expression, we pick a type that:
     *  - meets all the constraints inferred in the inference phase,
     *  - is allowed by the expression kind,
     *  - and is legal at runtime, so things like i5 get expanded to i8.
     * We are still inferring constraints in this phase when we can! Picking a
     * type is a fallible operation, and if no valid type is found, that's a
     * type error. But often, if we do pick a valid type, it allows us to
     * tighten the constraints of other types involved in the expression. So we
     * generally try to propagate this information by re-unifying concrete
     * types with remaining variable types.
     */

    struct InferenceContext;

    inline bool isTypeParameter(Function* function, AST ast) {
        if (!isTypeExpression(ast, MayInstantiate))
            return false;

        Type type = evaluateType(ast.module, function, ast);

        // Atom types are always interpreted as values, not type parameters,
        // even though they are technically type expressions.
        if (isAtom(type))
            return false;

        return true;
    }

    struct Evaluation {
        TypeIndex t : Limits::TypesPerCompilationBits;
        enum EvaluationKind {
            TypeEvaluation,
            NodeEvaluation,
            UnsignedConst,
            IntConst,
            FloatConst,
            BoolConst,
            CharConst,
            FirstConstant = UnsignedConst
        };

        EvaluationKind kind = TypeEvaluation;
        ASTWord ast;

        inline TypeIndex typeIndex() const {
            return t;
        }

        inline Type type(TypeSystem& ctx) const {
            return ctx.get(typeIndex());
        }

        inline Type type(TypeSystem* ctx) const {
            return type(*ctx);
        }

        inline Type type(Module* ctx) const {
            return type(*ctx->types);
        }

        inline bool isType() const {
            return kind == TypeEvaluation;
        }

        inline bool isNode() const {
            return kind == NodeEvaluation;
        }

        inline bool isKnownValue() const {
            return kind >= FirstConstant;
        }

        inline bool isKnownBool() const {
            return kind == BoolConst;
        }

        inline bool asBool(Module* module) const {
            assert(isKnownBool());
            return AST(module, ast).boolConst();
        }

        inline bool isKnownChar() const {
            return kind == CharConst;
        }

        inline u32 asChar(Module* module) const {
            assert(isKnownChar());
            return AST(module, ast).charConst();
        }

        inline bool isKnownFloat() const {
            return kind == FloatConst;
        }

        inline double asFloat(Module* module) const {
            if LIKELY(isKnownFloat())
                return AST(module, ast).floatConst();
            if (isKnownSigned())
                return double(asSigned(module));
            if (isKnownUnsigned())
                return double(asUnsigned(module));
            unreachable("Failed to convert to float.");
        }

        inline bool isKnownSigned() const {
            return kind == IntConst;
        }

        inline bool isKnownUnsigned() const {
            return kind == UnsignedConst;
        }

        inline bool isKnownInteger() const {
            return isKnownSigned() || isKnownUnsigned();
        }

        inline u64 asUnsigned(Module* module) const {
            if (isKnownUnsigned())
                return AST(module, ast).uintConst();
            if (isKnownSigned()) {
                i64 i = AST(module, ast).intConst();
                assert(i >= 0);
                return i;
            }
            unreachable("Failed to convert to unsigned.");
        }

        inline i64 asSigned(Module* module) const {
            if (isKnownSigned())
                return AST(module, ast).intConst();
            if (isKnownUnsigned()) {
                u64 u = AST(module, ast).uintConst();
                assert(u < 1ull << 63);
                return u;
            }
            unreachable("Failed to convert to signed.");
        }

        inline AST node(Module* module) {
            if (ast.isRef())
                return module->node(ast.child);
            else
                return AST(module, ast);
        }
    };

    inline Evaluation fromType(TypeIndex type) { return { .t = type, .kind = Evaluation::TypeEvaluation }; }
    inline Evaluation fromType(Type type) { return fromType(type.index); }

    inline Evaluation fromNode(TypeIndex type, AST ast) {
        Evaluation eval;
        eval.t = type;
        eval.kind = Evaluation::NodeEvaluation;
        eval.ast.makeRef(ast.node);
        return eval;
    }

    // Bit of a tricky representation here. To save on memory and simplify node
    // replacement, constant values are represented as AST nodes that encode
    // that constant. For primitives, that means inline-encoded AST nodes. If
    // we expand constant prop to compound types in the future, those might be
    // references to compound AST nodes instead.
    //
    // A constant evaluation can never evolve in future iterations to discover
    // new type constraints. So, constants are always considered Boring.

    inline Evaluation makeSigned(Module* module, i64 i) {
        AST ast = module->add(ASTKind::Int, Constant::IntConst(i));
        return Evaluation { .t = I64, .kind = Evaluation::IntConst, .ast = ast.firstWord() };
    }

    inline Evaluation makeUnsigned(Module* module, u64 i) {
        AST ast = module->add(ASTKind::Unsigned, Constant::UnsignedConst(i));
        return Evaluation { .t = U64, .kind = Evaluation::UnsignedConst, .ast = ast.firstWord() };
    }

    inline Evaluation makeFloat(Module* module, f64 f) {
        AST ast = module->add(ASTKind::Float, Constant::FloatConst(f));
        return Evaluation { .t = F64, .kind = Evaluation::FloatConst, .ast = ast.firstWord() };
    }

    inline Evaluation makeBool(Module* module, bool b) {
        AST ast = module->add(ASTKind::Bool, Constant::BoolConst(b));
        return Evaluation { .t = Bool, .kind = Evaluation::BoolConst, .ast = ast.firstWord() };
    }

    inline Evaluation makeChar(Module* module, u32 c) {
        AST ast = module->add(ASTKind::Char, Constant::CharConst(c));
        return Evaluation { .t = Char, .kind = Evaluation::CharConst, .ast = ast.firstWord() };
    }

    inline Evaluation fromValue(Module* module, Value value) {
        switch (value.kind()) {
            case Value::Int:
                return makeSigned(module, value.i);
            case Value::Unsigned:
                return makeUnsigned(module, value.u);
            case Value::Char:
                return makeChar(module, value.ch);
            case Value::Bool:
                return makeBool(module, value.b);
            case Value::Float:
                return makeFloat(module, value.f);
            default:
                unreachable("Can't turn value ", value, " into a constant.");
        }
    }

    constexpr static u64 ConstantNodeMask = 1ull << u64(ASTKind::Int)
        | 1ull << u64(ASTKind::Unsigned)
        | 1ull << u64(ASTKind::Float)
        | 1ull << u64(ASTKind::Char)
        | 1ull << u64(ASTKind::Bool)
        | 1ull << u64(ASTKind::String);

    Type naturalType(AST ast) {
        Module* module = ast.module;
        switch (ast.kind()) {
            case ASTKind::Int:
                return naturalSignedType(module, ast.intConst());
            case ASTKind::Unsigned:
                return naturalUnsignedType(module, ast.uintConst());
            case ASTKind::Float:
                return module->f64Type();
            case ASTKind::Char:
                return module->charType();
            case ASTKind::Bool:
                return module->boolType();
            case ASTKind::String: {
                auto len = (u32)module->str(ast.stringConst()).size();
                if (len == 0)
                    return module->sliceType(module->i8Type());
                return module->arrayType(module->i8Type(), len);
            }
            default:
                unreachable("Invalid AST node ", ast, " to compute late natural type.");
        }
    }

    Type typeOf(Function* function, AST ast) {
        if UNLIKELY(u64(ast.kind()) < 64 && (1ull << u64(ast.kind()) & ConstantNodeMask))
            return naturalType(ast);
        return expand(ast.type(function));
    }

    Type typeOf(AST ast, u32 i) {
        if UNLIKELY(u64(ast.child(i).kind()) < 64 && (1ull << u64(ast.child(i).kind()) & ConstantNodeMask))
            return naturalType(ast.child(i));
        if (ast.child(i).kind() == ASTKind::ResolvedFunction)
            return expand(ast.child(i).resolvedFunction()->type());
        if (ast.child(i).kind() == ASTKind::Capture)
            return expand(ast.module->type(ast.function()->captures[ast.child(i).variable()].type));
        if (ast.child(i).isVariable())
            return expand(ast.module->type(ast.child(i).varInfo(ast.function()).type));
        return expand(ast.child(i).type(ast.function()));
    }

    Type typeOf(AST ast) {
        assert(!ast.isLeaf());
        return expand(ast.type(ast.function()));
    }

    Type typeOf(ChangePosition pos) {
        return pos.child == -1 ? typeOf(pos.ast) : typeOf(pos.ast, pos.child);
    }

    inline Type naturalType(Module* module, Evaluation evaluation) {
        if (evaluation.isKnownValue()) {
            if (evaluation.isKnownFloat())
                return module->type(ReservedTypes::RangeF32F64); // Optimistically assume f32.
            if (evaluation.isKnownUnsigned() || (evaluation.isKnownSigned() && evaluation.asSigned(module) >= 0)) {
                u64 value = evaluation.isKnownSigned() ? (u64)evaluation.asSigned(module) : evaluation.asUnsigned(module);
                u64 bits = 64 - clz64(value);
                return module->types->unsignedRange(bits);
            }
            if (evaluation.isKnownSigned()) {
                i64 value = evaluation.asSigned(module);
                assert(value < 0); // Otherwise treat it like an unsigned.
                u64 positive = -(value + 1);
                u64 bits = 64 - clz64(positive);
                assert(bits <= 63); // Otherwise, we shouldn't have been a signed in the first place.
                return module->types->signedRange(bits + 1);
            }
            if (evaluation.isKnownBool())
                return module->boolType();
            if (evaluation.isKnownChar())
                return module->charType();
            unreachable("Could not pick natural type for constant value.");
        }
        return evaluation.type(module->types);
    }

    Type concreteType(Module* module, Type type);

    Type naturalSignedType(Module* module, i64 value) {
        return concreteType(module, naturalType(module, fromValue(module, boxInt(value))));
    }

    Type naturalUnsignedType(Module* module, u64 value) {
        return concreteType(module, naturalType(module, fromValue(module, boxUnsigned(value))));
    }

    // Here's where we do obligate constant folding, first for unary operators.
    // If an expression is safely foldable and creates no observable effects
    // (including both runtime effects like overflow, and compile-time effects
    // like type errors) we in-place substitute the more complicated expression
    // with a literal constant node.
    //
    // Because we expect all constant folding to be resolved in the initial
    // pass, because it doesn't depend on more derived type information, no new
    // node we create is considered "interesting" yet. Constant evaluations are
    // implicitly Boring, all type evaluations originating in fold() should
    // also be Boring.

    Evaluation fold(Module* module, Function* function, AST ast, Evaluation operand) {
        switch (ast.kind()) {
            case ASTKind::Plus:
            case ASTKind::Paren:
                return operand;
            case ASTKind::Minus:
                if (operand.isKnownFloat())
                    return makeFloat(module, -operand.asFloat(module));
                if (operand.isKnownUnsigned()) {
                    auto u = operand.asUnsigned(module);
                    if (u == 0) // -0 = 0
                        return operand;
                    if (u <= 1ull << 63)
                        return makeSigned(module, i64(~(u - 1ull)));
                    return fromType(U64);
                }
                if (operand.isKnownSigned()) {
                    auto i = operand.asSigned(module);
                    if (i < 0)
                        return makeUnsigned(module, u64(~i) + 1ull);
                    return makeSigned(module, -i);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Not:
                assert(operand.isKnownBool());
                return makeBool(module, !operand.asBool(module));
            case ASTKind::BitNot:
                if (operand.isKnownSigned())
                    return makeSigned(module, ~operand.asSigned(module));
                if (operand.isKnownUnsigned())
                    return makeUnsigned(module, ~operand.asUnsigned(module));
                unreachable("Unexpected constant kind when folding ", ast);
            default:
                unreachable("Tried to fold unfoldable node ", ast);
        }
    }

    // Helper to fold binary expressions with all-constant operands.

    Evaluation::EvaluationKind unifyKind(Module* module, const Evaluation& lhs, const Evaluation& rhs) {
        if (lhs.kind == rhs.kind)
            return lhs.kind;
        if (lhs.isKnownFloat() || rhs.isKnownFloat())
            return Evaluation::FloatConst;
        if ((lhs.isKnownSigned() && rhs.isKnownUnsigned()) || (lhs.isKnownUnsigned() && rhs.isKnownSigned())) {
            i64 i = lhs.isKnownSigned() ? lhs.asSigned(module) : rhs.asSigned(module);
            u64 u = lhs.isKnownUnsigned() ? lhs.asUnsigned(module) : rhs.asUnsigned(module);
            if (i >= 0)
                return Evaluation::UnsignedConst;
            if (u >= 1ull << 63ull)
                return Evaluation::TypeEvaluation; // Can't unify.
            return Evaluation::IntConst;
        }
        unreachable("Couldn't unify constant kinds.");
    }

    // ...and here's the folding rules for binary operators.

    Evaluation fold(Module* module, Function* function, AST ast, Evaluation lhs, Evaluation rhs) {
        // We return a type-only evaluation if folding failed.

        auto destKind = unifyKind(module, lhs, rhs);
        switch (ast.kind()) {
            case ASTKind::Add:
                if (destKind == Evaluation::FloatConst)
                    return makeFloat(module, lhs.asFloat(module) + rhs.asFloat(module));
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    if (addOverflows<u64>(l, r))
                        return fromType(U64); // Don't fold.
                    return makeUnsigned(module, l + r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    if (addOverflows<i64>(l, r))
                        return fromType(I64); // Don't fold.
                    return makeSigned(module, l + r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Sub:
                if (destKind == Evaluation::FloatConst)
                    return makeFloat(module, lhs.asFloat(module) - rhs.asFloat(module));
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    if (subOverflows<u64>(l, r))
                        return fromType(U64); // Don't fold.
                    return makeUnsigned(module, l - r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    if (subOverflows<i64>(l, r))
                        return fromType(I64); // Don't fold.
                    return makeSigned(module, l - r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Mul:
                if (destKind == Evaluation::FloatConst)
                    return makeFloat(module, lhs.asFloat(module) * rhs.asFloat(module));
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    if (mulOverflows<u64>(l, r))
                        return fromType(U64); // Don't fold.
                    return makeUnsigned(module, l * r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    if (mulOverflows<i64>(l, r))
                        return fromType(I64); // Don't fold.
                    return makeSigned(module, l * r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Div:
                if (destKind == Evaluation::FloatConst)
                    return makeFloat(module, lhs.asFloat(module) / rhs.asFloat(module));
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    if (r == 0)
                        return fromType(U64); // Don't fold if we'd divide by zero.
                    return makeUnsigned(module, l / r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    if (r == 0 || (r == -1 && (l & l + 1) == 0 && clz64(l) % 8 == 0))
                        return fromType(I64); // Don't fold if we'd divide by zero, or underflow.
                    return makeSigned(module, l / r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Rem:
                if (destKind == Evaluation::FloatConst)
                    return makeFloat(module, frem(lhs.asFloat(module), rhs.asFloat(module)));
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    if (r == 0)
                        return fromType(U64); // Don't fold if we'd divide by zero.
                    return makeUnsigned(module, l % r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    if (r == 0 || (r == -1 && (l & l + 1) == 0 && clz64(l) % 8 == 0))
                        return fromType(I64); // Don't fold if we'd divide by zero, or underflow.
                    return makeSigned(module, l % r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Exp:
                if (destKind == Evaluation::FloatConst)
                    return makeFloat(module, fpow(lhs.asFloat(module), rhs.asFloat(module)));
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    if (auto result = upowOrOverflow(l, r))
                        return makeUnsigned(module, *result);
                    return fromType(U64); // Don't fold if we overflow.
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    if (r < 0)
                        return makeFloat(module, fpow(l, r));
                    if (auto result = ipowOrOverflow(l, r))
                        return makeSigned(module, *result);
                    return fromType(I64); // Don't fold if we overflow.
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitAnd:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, l & r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, l & r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitXor:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, l ^ r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, l ^ r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitOr:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, l | r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, l | r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitShl:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, l << r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, l << r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitShr:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, l >> r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, l >> r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitRol:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, rol<u64>(l, r));
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, rol<i64>(l, r));
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::BitRor:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeUnsigned(module, ror<u64>(l, r));
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeSigned(module, ror<i64>(l, r));
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Less:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst || destKind == Evaluation::FloatConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeBool(module, l < r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeBool(module, l < r);
                }
                if (destKind == Evaluation::FloatConst) {
                    f64 l = lhs.asFloat(module), r = rhs.asFloat(module);
                    return makeBool(module, l < r);
                }
                if (destKind == Evaluation::CharConst) {
                    u32 l = lhs.asChar(module), r = rhs.asChar(module);
                    return makeBool(module, l < r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::LessEq:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst || destKind == Evaluation::FloatConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeBool(module, l <= r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeBool(module, l <= r);
                }
                if (destKind == Evaluation::FloatConst) {
                    f64 l = lhs.asFloat(module), r = rhs.asFloat(module);
                    return makeBool(module, l <= r);
                }
                if (destKind == Evaluation::CharConst) {
                    u32 l = lhs.asChar(module), r = rhs.asChar(module);
                    return makeBool(module, l <= r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Greater:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst || destKind == Evaluation::FloatConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeBool(module, l > r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeBool(module, l > r);
                }
                if (destKind == Evaluation::FloatConst) {
                    f64 l = lhs.asFloat(module), r = rhs.asFloat(module);
                    return makeBool(module, l > r);
                }
                if (destKind == Evaluation::CharConst) {
                    u32 l = lhs.asChar(module), r = rhs.asChar(module);
                    return makeBool(module, l > r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::GreaterEq:
                assert(destKind == Evaluation::UnsignedConst || destKind == Evaluation::IntConst || destKind == Evaluation::FloatConst);
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeBool(module, l >= r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeBool(module, l >= r);
                }
                if (destKind == Evaluation::FloatConst) {
                    f64 l = lhs.asFloat(module), r = rhs.asFloat(module);
                    return makeBool(module, l >= r);
                }
                if (destKind == Evaluation::CharConst) {
                    u32 l = lhs.asChar(module), r = rhs.asChar(module);
                    return makeBool(module, l >= r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::Equal:
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeBool(module, l == r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeBool(module, l == r);
                }
                if (destKind == Evaluation::BoolConst) {
                    bool l = lhs.asBool(module), r = rhs.asBool(module);
                    return makeBool(module, l == r);
                }
                if (destKind == Evaluation::FloatConst) {
                    f64 l = lhs.asFloat(module), r = rhs.asFloat(module);
                    return makeBool(module, l == r);
                }
                if (destKind == Evaluation::CharConst) {
                    u32 l = lhs.asChar(module), r = rhs.asChar(module);
                    return makeBool(module, l == r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            case ASTKind::NotEqual:
                if (destKind == Evaluation::UnsignedConst) {
                    u64 l = lhs.asUnsigned(module), r = rhs.asUnsigned(module);
                    return makeBool(module, l != r);
                }
                if (destKind == Evaluation::IntConst) {
                    i64 l = lhs.asSigned(module), r = rhs.asSigned(module);
                    return makeBool(module, l != r);
                }
                if (destKind == Evaluation::BoolConst) {
                    bool l = lhs.asBool(module), r = rhs.asBool(module);
                    return makeBool(module, l != r);
                }
                if (destKind == Evaluation::FloatConst) {
                    f64 l = lhs.asFloat(module), r = rhs.asFloat(module);
                    return makeBool(module, l != r);
                }
                if (destKind == Evaluation::CharConst) {
                    u32 l = lhs.asChar(module), r = rhs.asChar(module);
                    return makeBool(module, l != r);
                }
                unreachable("Unexpected constant kind when folding ", ast);
            default:
                return {};
        }
    }

    Type pickTypeFromEqualPair(Type lhs, Type rhs) {
        // Kind of a painful special case...because we have an equality
        // relation, not a directional relation like in other binary ops, we
        // have the possibility of a range type in the input (other ops will
        // eliminate the range as bounds of the result var). So we have an
        // additional step of picking a reasonable type from the inputs to
        // verify.
        bool lhsRange = lhs.isRange(), rhsRange = rhs.isRange();
        if (!lhsRange)
            return lhs;
        if (!rhsRange)
            return rhs;
        return lhs.types->encode<TypeKind::Range>(leastCommonSupertype(lhs.asRange().lowerBound(), rhs.asRange().lowerBound(), nullptr, InPlace), greatestCommonSubtype(lhs.asRange().upperBound(), rhs.asRange().upperBound(), nullptr, InPlace));
    }

    Type concreteType(Module* module, Type type) {
        if (type.index < FirstAbstractReservedType) // Non-abstract reserved types are canonical.
            return type;
        if (type.isRange())
            return canonicalTypeInBounds(module->types, type.asRange().lowerBound(), type.asRange().upperBound());
        type.concretify();
        return expand(type);
    }

    // Moving on to actual inference. Type inference in Clover involves three
    // passes:
    //
    // In the first pass, the "discovery" pass, we visit all nodes in the
    // provided AST, and try and discover type constraints. Trivially typed
    // nodes like constants return constant evaluations, and we try to fold
    // constant operations as much as possible to refine our inferred types.
    // In cases where we do not know the type, we create a type variable, and
    // bind it to the node that produces the value of that type. We tentatively
    // rely on the fact that all type variables must be created in this pass,
    // and not later. Once the pass is done, we call into the type constraint
    // solver (see clover::Constraints in type.h) to compute sensible upper and
    // lower bounds for all nodes. At this stage, we also establish an ordering
    // of nodes to revisit in the next pass.
    //
    // In the next pass, we use dependency information learned from the first
    // pass to revisit a subset of nodes in topological order. Nodes with
    // cyclic dependencies on each other, specifically the members of a
    // strongly-connected component, are visited in arbitrary order. We use
    // this pass to make typechecking decisions that rely on previously known
    // information but can't encode their behavior easily into a system of
    // subtyping constraints - consider something like overloading, which is
    // easy to express procedurally as a ranking of different options, but hard
    // to represent structurally (needing intersection types or some relative).
    // Since we can only learn typing information either from the first pass,
    // or from other nodes in this pass, we use this dependency ordering to try
    // and ensure whenever possible that all possible information that may
    // influence the resolution of a node is available by the time we reach it.
    //
    // In the final pass, we do any remaining checks that rely on concrete type
    // information, and are otherwise difficult to integrate into the
    // constraint graph. This includes things like constructors, where the
    // result type is known even before type inference, but checking if the
    // constructor is valid requires concrete knowledge of the inputs. If we
    // handled such cases via ordering constraints, we run the risk of picking
    // too early, when there's really no need to do so since checking the
    // constructor does not influence the values of other type variables.

    struct InferenceContext {
        vec<AST, 16>* lateChecks;
        vec<TypeIndex, 16>* lateResolves;
        vec<Function*, 16>* instantiatedFunctions;
        vec<ConstraintIndex, 32>* order;
        vec<Function*>* closuresToFinalize;
        Constraints* constraints;
        InferenceContext* parent;
        Function* currentInstantiation;

        inline void checkLater(AST ast) {
            assert(!ast.isLeaf()); // Otherwise it's hard to recover information about this node later.
            lateChecks->push(ast);
        }

        inline void ensureResolved(Type type) {
            if UNLIKELY(config::verboseUnify >= 2)
                println("[TYPE]\tMarking type ", type, " as resolved later.");
            lateResolves->push(type.index);
        }
    };

    Value createEnv(Module* module, Function* function) {
        Value value;
        if (function) {
            if (!function->constants.size())
                return Value();
            value = makeArrayWithLength(function->constants.size());
            for (auto i : indices(function->constants)) {
                ConstInfo& info = function->constants[i];
                Scope* origin = info.origin;
                if (origin && origin->function == function) {
                    // Default to undefined.
                    set(value, boxUnsigned(i), Value());
                } else if (origin && origin->module == module) {
                    // Our ConstInfo stores the index of the correct value in
                    // an outer scope in this module. Since it's an outer
                    // scope, it should be populated by now.
                    Value outer = origin->function ? origin->function->constants[info.value.u].value : origin->module->globalConstants[info.value.u].value;
                    info.value = outer;
                    info.origin = nullptr;
                    set(value, boxUnsigned(i), outer);
                } else {
                    // This is a value from some other module, who knows where
                    // it's from. The one thing we do know is that it should
                    // already have been initialized to its final value when we
                    // initially defined this constant, so we can just use it
                    // directly. None of that "storing the index in the
                    // constant table" trickery.
                    set(value, boxUnsigned(i), info.value);
                }
            }
        } else {
            if (!module->globalConstants.size())
                return Value();
            value = makeArrayWithLength(module->globalConstants.size());
            for (const auto& [i, info] : enumerate(module->globalConstants)) {
                Scope* origin = info.origin;
                if (origin && origin->module == module) {
                    // Default to undefined.
                    set(value, boxUnsigned(i), Value());
                } else
                    set(value, boxUnsigned(i), info.value);
            }
        }
        return value;
    }

    void evaluateConstantDecls(Module* module, Function* function, Value env) {
        vec<NodeIndex>* defs;
        if (function)
            defs = &function->constDeclOrder;
        else
            defs = &module->constDeclOrder;
        for (NodeIndex i : *defs) {
            AST constDecl = module->node(i);
            assert(constDecl.kind() == ASTKind::ConstVarDecl);

            Value value = eval(env, constDecl.child(1));
            assert(constDecl.child(0).kind() == ASTKind::Const || constDecl.child(0).kind() == ASTKind::GlobalConst);
            set(env, boxUnsigned(constDecl.child(0).constId()), value);
        }
    }

    void finalizeConstants(Module* module, Function* function, Value env) {
        if (env.kind() == Value::Undefined)
            return;
        for (u32 i = 0; i < env.getObj().indices->length; i ++) {
            auto& info = function ? function->constants[i] : module->globalConstants[i];
            info.origin = nullptr;
            info.value = get(env, boxUnsigned(i));
        }
    }

    Evaluation infer(InferenceContext& ctx, Function* function, AST ast);
    void refineGraph(Module* module, InferenceContext& ctx, InferenceContext* parent);
    void check(InferenceContext& ctx, Function* function, AST ast);

    ALWAYSINLINE Evaluation inferChild(InferenceContext& ctx, Function* function, AST ast, u32 i) {
        auto eval = infer(ctx, function, ast.child(i));
        if (eval.isKnownValue() || eval.isNode())
            ast.setChild(i, eval.node(ast.module));
        return eval;
    }

    struct TypeEvaluation : public Evaluation {
        inline TypeEvaluation(const Evaluation& eval):
            Evaluation(eval) {}
    };

    inline TypeEvaluation toType(Module* module, Evaluation evaluation) {
        return evaluation.isKnownValue() ? fromType(naturalType(module, evaluation)) : evaluation;
    }

    void unify(Type srcType, Type destType, InferenceContext& ctx) {
        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tUnifying ", srcType, " onto ", destType, ", constraining, coercing");
        auto result = srcType.unifyOnto(destType, ctx.constraints, Constraining);

        if (!result) {
            printTypeVariableState(srcType.types);
            type_error("Failed to unify ", srcType, " onto ", destType);
        }
    }

    void unify(Type srcType, Type destType, AST ast, InferenceContext& ctx) {
        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tUnifying ", srcType, " onto ", destType, " at ", ASTWithPos(ast), ", constraining, coercing");
        auto result = srcType.unifyOnto(destType, ctx.constraints, Constraining);

        if (!result) {
            printTypeVariableState(srcType.types);
            type_error("Failed to unify ", srcType, " onto ", destType, " in ", ast);
        }
    }

    void unify(Evaluation src, Type destType, AST ast, InferenceContext& ctx) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        unify(src.type(ast.module), destType, ast, ctx);
    }

    void unify(Type srcType, AST ast, InferenceContext& ctx) {
        unify(srcType, ast.type(), ast, ctx);
    }

    void unify(Evaluation src, AST ast, InferenceContext& ctx) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        unify(src.type(ast.module), ast, ctx);
    }

    void unifyEqual(Type srcType, Type destType, AST ast, InferenceContext& ctx) {
        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tUnifying ", srcType, " onto ", destType, " at ", ast, ", constraining, equal");
        auto result = srcType.unifyOnto(destType, ctx.constraints, Constraining | MustBeEqual);

        if (!result) {
            printTypeVariableState(srcType.types);
            type_error("Failed to unify ", srcType, " onto ", destType, " in ", ast);
        }
    }

    void unifyEqual(Evaluation src, Type destType, AST ast, InferenceContext& ctx) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        unifyEqual(src.type(ast.module), destType, ast, ctx);
    }

    void unifyEqual(Type srcType, AST ast, InferenceContext& ctx) {
        unifyEqual(srcType, ast.type(), ast, ctx);
    }

    void unifyEqual(Evaluation src, AST ast, InferenceContext& ctx) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        unifyEqual(src.type(ast.module), ast, ctx);
    }

    void unifySubstituting(Type srcType, Type destType, AST ast, InferenceContext& ctx) {
        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tUnifying ", srcType, " onto ", destType, " at ", ast, ", constraining, substituting");
        auto result = srcType.unifyOnto(destType, ctx.constraints, Constraining | MustSubstitute);

        if (!result) {
            printTypeVariableState(srcType.types);
            type_error("Failed to unify ", srcType, " onto ", destType, " in ", ast);
        }
    }

    void unifySubstituting(Evaluation src, Type destType, AST ast, InferenceContext& ctx) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        unifySubstituting(src.type(ast.module), destType, ast, ctx);
    }

    void unifySubstituting(Type srcType, AST ast, InferenceContext& ctx) {
        unifySubstituting(srcType, ast.type(), ast, ctx);
    }

    void unifySubstituting(Evaluation src, AST ast, InferenceContext& ctx) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        unifySubstituting(src.type(ast.module), ast, ctx);
    }

    void unifyInPlaceSubstituting(Type srcType, Type destType, AST ast) {
        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tUnifying ", srcType, " onto ", destType, " at ", ast, ", in-place, substituting");
        auto result = srcType.unifyOnto(destType, nullptr, InPlace | MustSubstitute);
        if (!result) {
            printTypeVariableState(srcType.types);
            type_error("Failed to in-place unify ", srcType, " onto ", destType, " in ", ast);
        }
    }

    void unifyInPlace(Type srcType, Type destType, AST ast) {
        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tUnifying ", srcType, " onto ", destType, " at ", ast, ", in-place, coercing");
        auto result = srcType.unifyOnto(destType, nullptr, InPlace);
        if (!result) {
            printTypeVariableState(srcType.types);
            type_error("Failed to in-place unify ", srcType, " onto ", destType, " in ", ast);
        }
    }

    void unifyInPlace(Evaluation src, Type destType, AST ast) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        return unifyInPlace(src.type(ast.module), destType, ast);
    }

    void unifyInPlace(Type srcType, AST ast) {
        return unifyInPlace(srcType, ast.type(), ast);
    }

    void unifyInPlace(Evaluation src, AST ast) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        return unifyInPlace(src.type(ast.module), ast);
    }

    bool canUnify(Type srcType, Type destType, AST ast) {
        auto result = srcType.unifyOnto(destType, nullptr, Query);
        return result == UnifySuccess;
    }

    bool canUnify(Evaluation src, Type destType, AST ast) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        return canUnify(src.type(ast.module), destType, ast);
    }

    bool canUnify(Type srcType, AST ast) {
        return canUnify(srcType, ast.type(), ast);
    }

    bool canUnify(Evaluation src, AST ast) {
        if (src.isKnownValue())
            src = toType(ast.module, src);
        return canUnify(src.type(ast.module), ast);
    }

    Evaluation fromNodeType(AST ast) {
        return fromType(ast.typeIndex());
    }

    void concretifyNode(AST ast) {
        ast.setType(concreteType(ast.module, ast.type()));
    }

    bool isSingleFieldUnresolved(AST ast) {
        assert(ast.kind() == ASTKind::GetField || ast.kind() == ASTKind::SetField || ast.kind() == ASTKind::AddrField);
        return isIdentifier(ast.child(1));
    }

    bool areMultipleFieldsUnresolved(AST ast) {
        assert(ast.kind() == ASTKind::GetFields || ast.kind() == ASTKind::SetFields || ast.kind() == ASTKind::AddrFields);
        return isIdentifier(ast.child(1));
    }

    Type eliminateRange(Type type) {
        if UNLIKELY(type.isRange())
            return type.types->var(type.asRange().lowerBound(), type.asRange().upperBound());
        return type;
    }

    Type inferredType(InferenceContext& ctx, Function* function, AST ast) {
        Module* module = function ? function->module : ctx.constraints->module;
        TypeSystem& types = *module->types;

        switch (ast.kind()) {
            case ASTKind::Local: {
                assert(function);
                Type type = types.get(ast.varInfo(function).type);
                if (type.isVar() && type.asVar().isEqual()) {
                    type = expand(type);
                    ast.varInfo(function).type = type.index;
                }
                return type;
            }
            case ASTKind::Global: {
                Type type = types.get(ast.varInfo().type);
                if (type.isVar() && type.asVar().isEqual()) {
                    type = expand(type);
                    ast.varInfo().type = type.index;
                }
                return type;
            }
            case ASTKind::Capture: {
                Type type = types.get(function->captures[ast.variable()].type);
                if (type.isVar() && type.asVar().isEqual()) {
                    type = expand(type);
                    function->captures[ast.variable()].type = type.index;
                }
                return type;
            }
            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
                return evaluateType(module, function, ast);
            case ASTKind::Int:
            case ASTKind::Unsigned:
            case ASTKind::Float:
            case ASTKind::Bool:
            case ASTKind::Char:
                return toType(module, infer(ctx, function, ast)).type(module);
            case ASTKind::String:
                return naturalType(ast);

            case ASTKind::ResolvedFunction: {
                return ast.resolvedFunction()->type();
            }

            case ASTKind::ResolvedOverloads:
                unreachable("Shouldn't try to get inferred type of overloaded function directly.");

            case ASTKind::Const:
                unreachable("Should have already eliminated constants and replaced them with their evaluations.");

            default:
                assert(!ast.isLeaf());
                return expand(ast.type());
        }
    }

    void addImplicitReturns(InferenceContext& ctx, Type returnType, AST parent, AST node, ChangePosition toChange) {
        Module* module = node.module;
        if (parent.function()->isCoroutine)
            return;
        switch (node.kind()) {
            case ASTKind::IfElse:
                addImplicitReturns(ctx, returnType, node, node.child(1), { node, 1 });
                addImplicitReturns(ctx, returnType, node, node.child(2), { node, 2 });
                return;
            case ASTKind::Match:
                for (AST matchCase : node.children(1))
                    addImplicitReturns(ctx, returnType, matchCase, matchCase.child(1), { matchCase, 1 });
                // TODO: Exhaustivity checking. Probably should be done somewhere other than here?
                return;
            case ASTKind::Do: {
                if (node.arity() == 0)
                    return;
                AST last = node.child(node.arity() - 1);
                addImplicitReturns(ctx, returnType, node, last, { node, node.arity() - 1 });
                return;
            }
            case ASTKind::Return:
                return;
            default: {
                if (returnType == module->voidType()) {
                    // It could be expensive to reallocate a whole block to
                    // append a void return, so we add a `then` expression that
                    // can be easily substituted in place of the previous
                    // expression.
                    AST voidReturn = module->add(ASTKind::Return, toChange.origin(), parent.scope(), module->voidType(), Missing);
                    AST result = module->add(ASTKind::Then, voidReturn.origin(), parent.scope(), module->invalidType(), node.reconstituteOrigin(toChange.origin()), voidReturn.reconstituteOrigin());
                    toChange.replaceWith(result);
                } else {
                    AST newReturn = module->add(ASTKind::Return, toChange.origin(), parent.scope(), module->voidType(), node.reconstituteOrigin(toChange.origin()));
                    unify(inferredType(ctx, parent.function(), node), returnType, newReturn, ctx);
                    toChange.replaceWith(newReturn);
                }
            }
        }
    }

    Type evaluateType(Module* module, Function* function, AST ast) {
        if (ast.kind() == ASTKind::GlobalTypename)
            return module->type(ast.varInfo().type);
        if (ast.kind() == ASTKind::Typename)
            return module->type(ast.varInfo(function).type);
        return ast.type();
    }

    void inferLoopBinding(InferenceContext& ctx, Function* function, AST ast, u32 i) {
        auto binding = ast.child(i);
        auto var = ast.type();
        switch (binding.kind()) {
            case ASTKind::RangeIncrBinding:
            case ASTKind::RangeDecrBinding:
                ctx.constraints->constrainOrder(inferChild(ctx, function, binding, 0).type(ast.module), var);
                ctx.constraints->constrainOrder(inferChild(ctx, function, binding, 2).type(ast.module), var);
                break;
            case ASTKind::IteratorBinding:
                ctx.constraints->constrainOrder(inferChild(ctx, function, binding, 1).type(ast.module), var);
                break;
            default:
                unreachable("Binding node ", binding, " in for loop is not a valid binding.");
        }
    }

    Type inferPattern(InferenceContext& ctx, Function* function, Type parentType, AST pattern) {
        // At the inference stage, all we really want to do for cases is
        // propagate the type info we know from the pattern (since this should
        // usually be statically known after resolution) into any pattern
        // variables so we can discover constraints on those variables. We do
        // some validation of the patterns too.
        //
        // Note: parentType is allowed to be InvalidType, in case we don't know
        // any target type from the parent pattern.

        Module* module = pattern.module;
        Type type;
        switch (pattern.kind()) {
            case ASTKind::Int:
                type = naturalType(module, makeSigned(module, pattern.intConst()));
                if (parentType)
                    unify(type, parentType, pattern, ctx);
                return type;
            case ASTKind::Unsigned:
                type = naturalType(module, makeUnsigned(module, pattern.uintConst()));
                if (parentType)
                    unify(type, parentType, pattern, ctx);
                return type;
            case ASTKind::Float:
                type = naturalType(module, makeFloat(module, pattern.floatConst()));
                if (parentType)
                    unify(type, parentType, pattern, ctx);
                return type;
            case ASTKind::Bool:
                if (parentType)
                    unify(module->boolType(), parentType, pattern, ctx);
                return module->boolType();
            case ASTKind::Char:
                if (parentType)
                    unify(module->charType(), parentType, pattern, ctx);
                return module->charType();
            case ASTKind::String: {
                Type type = naturalType(pattern);
                if (parentType)
                    unify(type, parentType, pattern, ctx);
                return type;
            }

            case ASTKind::Splat:
                // Splats should contain a variable declaration as their
                // only child.
                type_assert(pattern.arity() == 1);
                type_assert(pattern.child(0).kind() == ASTKind::VarDecl);
                inferPattern(ctx, function, parentType, pattern.child(0));
                return module->bottomType(); // Anything is acceptable.

            case ASTKind::VarDecl:
                if (parentType)
                    unify(parentType, pattern.type(), pattern, ctx);
                ctx.ensureResolved(pattern.type());
                return pattern.type();

            case ASTKind::Tuple: {
                if (parentType)
                    type_assert(parentType.isTuple());
                vec<TypeIndex> overallTypes;
                for (u32 i = 0; i < pattern.arity(); i ++) {
                    if (pattern.child(i).kind() == ASTKind::Splat) {
                        type_assert(i == pattern.arity() - 1);
                        Type childType = module->invalidType();
                        if (parentType) {
                            auto tupleType = parentType.asTuple();
                            vec<TypeIndex> remainingTypes;
                            for (u32 j = i; j < tupleType.count(); j ++)
                                remainingTypes.push(tupleType.fieldTypeIndex(j));
                            childType = module->tupleType(remainingTypes);
                            pattern.child(i).setType(childType);
                            overallTypes.push(childType.index);
                        } else
                            overallTypes.push(module->varType().index);
                        inferPattern(ctx, function, childType, pattern.child(i));
                        break;
                    }
                    overallTypes.push(inferPattern(ctx, function, parentType ? parentType.asTuple().fieldType(i) : module->invalidType(), pattern.child(i)).index);
                }
                pattern.setType(module->tupleType(overallTypes));
                return pattern.type();
            }

            case ASTKind::List:
                pattern.setType(module->sliceType(module->varType()));
                ctx.ensureResolved(pattern.type().asSlice().elementType());
                for (u32 i = 0; i < pattern.arity(); i ++) {
                    if (pattern.child(i).kind() == ASTKind::Splat) {
                        type_assert(i == pattern.arity() - 1
                            || (i < pattern.arity() - 1 && pattern.child(i + 1).kind() != ASTKind::Splat));
                        inferPattern(ctx, function, pattern.type(), pattern.child(i));
                    } else
                        inferPattern(ctx, function, pattern.type().asSlice().elementType(), pattern.child(i));
                }
                return pattern.type();

            case ASTKind::Construct:
                switch (pattern.type().kind()) {
                    case TypeKind::Named:
                        if (pattern.arity() == 1)
                            type_assert(pattern.type().asNamed().innerType() == Void);
                        else {
                            type_assert(pattern.arity() == 2);
                            inferPattern(ctx, function, pattern.type().asNamed().innerType(), pattern.child(1));
                        }
                        return pattern.type();
                    case TypeKind::Struct: {
                        auto structType = pattern.type().asStruct();
                        for (u32 i = 1; i < pattern.arity(); i ++) {
                            if (pattern.child(i).kind() == ASTKind::Splat) {
                                type_assert(i == pattern.arity() - 1);
                                vec<TypeIndex> remainingTypes;
                                for (u32 j = i - 1; j < structType.count(); j ++)
                                    remainingTypes.push(structType.fieldTypeIndex(j));
                                inferPattern(ctx, function, module->tupleType(remainingTypes), pattern.child(i));
                                break;
                            }

                            inferPattern(ctx, function, structType.fieldType(i - 1), pattern.child(i));
                        }
                        return pattern.type();
                    }
                    default:
                        type_error("Only named and struct types are allowed in constructor patterns.");
                }

            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::TypeField:
            case ASTKind::PtrType:
            case ASTKind::SliceType:
            case ASTKind::ArrayType:
            case ASTKind::TupleType:
            case ASTKind::FunType:
            case ASTKind::GenericInst:
                type = evaluateType(module, function, pattern);
                if (parentType)
                    unify(parentType, type, pattern, ctx);
                return type;

            default:
                unreachable("Invalid pattern node ", pattern);
        }
    }

    bool isOverloadedFunction(Function* function, AST ast) {
        return ast.kind() == ASTKind::ResolvedOverloads;
    }

    bool hasSplat(AST ast) {
        for (u32 i = 0; i < ast.arity(); i ++) if (ast.child(i).kind() == ASTKind::Splat)
            return true;
        return false;
    }

    void evaluateConstants(Module* module, Function* function);

    Evaluation infer(InferenceContext& ctx, Function* function, AST ast) {
        Module* module = ast.module;
        auto& types = *module->types;

        // Clobberable variables to use in cases. Don't assume they have any
        // specific value unless you set them in a case.
        Evaluation result, value, lhs, rhs;
        Type resultType, valueType, varType, lhsType, rhsType;

        switch (ast.kind()) {
            // Terminals

            case ASTKind::Local:
                assert(function);
                type_assert(!isOverloadedFunction(function, ast));
                return fromType(types.get(function->locals[ast.variable()].type));
            case ASTKind::Global:
                type_assert(!isOverloadedFunction(function, ast));
                return fromType(types.get(module->globals[ast.variable()].type));
            case ASTKind::Capture:
                type_assert(!isOverloadedFunction(function, ast));
                return fromType(types.get(function->captures[ast.variable()].type));
            case ASTKind::Int:
                return makeSigned(module, ast.intConst());
            case ASTKind::Unsigned:
                return makeUnsigned(module, ast.uintConst());
            case ASTKind::Float:
                return makeFloat(module, ast.floatConst());
            case ASTKind::Bool:
                return makeBool(module, ast.boolConst());
            case ASTKind::Char:
                return makeChar(module, ast.charConst());

            case ASTKind::Const:
                return fromValue(module, function->constants[ast.constId()].value);
            case ASTKind::GlobalConst:
                return fromValue(module, module->globalConstants[ast.constId()].value);

            case ASTKind::ResolvedFunction:
                return fromType(ast.resolvedFunction()->type());

            case ASTKind::EnsureFunction: {
                ast.setType(module->varType());
                ctx.ensureResolved(ast.type());

                // Sort of a weird situation. Unlike most other refined nodes,
                // we don't have a child type to schedule after, we're instead
                // trying to wait until we know contextually what function type
                // is expected. So we create a second variable purely for
                // scheduling purposes that depends on this expression's type.
                auto refinedType = module->varType(ast);
                ctx.ensureResolved(refinedType);
                if (ast.child(0).kind() == ASTKind::ResolvedFunction
                    && ast.child(0).resolvedFunction()->isGeneric
                    && !ast.child(0).resolvedFunction()->isVariadic) {
                    unify(ast.child(0).resolvedFunction()->type().cloneExpand(), ast.type(), ast, ctx);
                }
                ctx.constraints->constrainOrder(ast.type(), refinedType);
                return fromNodeType(ast);
            }

            case ASTKind::ResolvedGenericType:
            case ASTKind::Projection: {
                Type inst = instantiateType(ast);
                if (inst.isNamed() && inst.asNamed().innerType() == Void) {
                    // It's an atom, so it's allowed to be used in a value position.
                    return fromNode(inst.index, module->add(ASTKind::GenericInst, origin(), InvalidScope, inst, ast));
                }
                unreachable("Type expressions are not allowed in value positions unless they are atoms.");
            }

            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::TypeField:
            case ASTKind::GenericInst:
            case ASTKind::ArrayType:
            case ASTKind::SliceType:
            case ASTKind::OwnType:
            case ASTKind::UninitType:
            case ASTKind::PtrType:
            case ASTKind::TupleType: {
                Type type = evaluateType(module, function, ast);
                if (type.isNamed() && type.asNamed().innerType() == Void) {
                    // It's an atom, so it's allowed to be used in a value position.
                    if (isCase(type))
                        return fromType(module->rangeType(type, expand(rootParentType(type))));
                    return fromType(type);
                }
                return fromType(Void);
            }

            case ASTKind::FunType: {
                bool allAtoms = true;
                for (u32 i = 1; i < ast.arity(); i ++) {
                    Type type = evaluateType(module, function, ast.child(i));
                    if (!isAtom(type)) {
                        allAtoms = false;
                        break;
                    }
                }
                if (allAtoms) {
                    ast.setKind(ASTKind::Construct);
                    ast.setType(evaluateType(module, function, ast.child(0)));
                    return fromNodeType(ast);
                }
                unreachable("Type expressions are not allowed in value positions unless they are atoms.");
            }

            case ASTKind::Paren: {
                value = inferChild(ctx, function, ast, 0);
                if (value.isKnownValue())
                    return value;

                ast.setType(toType(module, value).type(module));
                return fromNodeType(ast);
            }

            // Arithmetic expressions

            case ASTKind::Plus:
            case ASTKind::Minus: {
                value = inferChild(ctx, function, ast, 0);

                if (value.isKnownValue())
                    result = fold(module, function, ast, value);
                if (result.isKnownValue())
                    return result;

                ast.setType(module->varType(module->bottomNumberType(), module->topNumberType()));
                ctx.ensureResolved(ast.type());
                unify(toType(module, value), ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::Add:
            case ASTKind::Sub:
            case ASTKind::Mul:
            case ASTKind::Div:
            case ASTKind::Rem:
            case ASTKind::Exp: {
                lhs = inferChild(ctx, function, ast, 0);
                rhs = inferChild(ctx, function, ast, 1);

                if (lhs.isKnownValue() && rhs.isKnownValue())
                    result = fold(module, function, ast, lhs, rhs);
                if (result.isKnownValue())
                    return result;

                lhs = toType(module, lhs), rhs = toType(module, rhs);
                ast.setType(module->varType(module->bottomNumberType(), module->topNumberType()));
                ctx.ensureResolved(ast.type());
                unify(lhs, ast, ctx);
                unify(rhs, ast, ctx);
                return fromNodeType(ast);
            }

            // Bitwise expressions

            case ASTKind::BitNot: {
                value = inferChild(ctx, function, ast, 0);

                if (value.isKnownValue())
                    result = fold(module, function, ast, value);
                if (result.isKnownValue())
                    return result;

                ast.setType(module->varType(module->bottomNumberType(), module->topIntegerType()));
                ctx.ensureResolved(ast.type());
                unify(toType(module, value), ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::BitAnd:
            case ASTKind::BitOr:
            case ASTKind::BitXor:
            case ASTKind::BitShl:
            case ASTKind::BitShr:
            case ASTKind::BitRol:
            case ASTKind::BitRor: {
                lhs = inferChild(ctx, function, ast, 0);
                rhs = inferChild(ctx, function, ast, 1);

                if (lhs.isKnownValue() && rhs.isKnownValue())
                    result = fold(module, function, ast, lhs, rhs);
                if (result.isKnownValue())
                    return result;

                lhs = toType(module, lhs), rhs = toType(module, rhs);
                ast.setType(module->varType(module->bottomNumberType(), module->topIntegerType()));
                ctx.ensureResolved(ast.type());
                unify(lhs, ast, ctx);
                unify(rhs, ast, ctx);
                return fromNodeType(ast);
            }

            // Comparison expressions

            case ASTKind::Less:
            case ASTKind::LessEq:
            case ASTKind::Greater:
            case ASTKind::GreaterEq:
            case ASTKind::Equal:
            case ASTKind::NotEqual: {
                lhs = inferChild(ctx, function, ast, 0);
                rhs = inferChild(ctx, function, ast, 1);
                if (lhs.isKnownValue() && rhs.isKnownValue())
                    result = fold(module, function, ast, lhs, rhs);
                if (result.isKnownValue())
                    return result;

                ast.setType(module->boolType());
                lhs = toType(module, lhs), rhs = toType(module, rhs);
                lhsType = lhs.type(module), rhsType = rhs.type(module);
                unifyEqual(lhsType, rhsType, ast, ctx);

                // Needed to check that the types we are comparing are allowed
                // to be compared. This sort of set-membership check is hard to
                // encode as type constraints and probably isn't worth worrying
                // about since we return a bool no matter what.
                ctx.checkLater(ast);

                return fromNodeType(ast);
            }

            // Logical expressions

            case ASTKind::Not: {
                value = inferChild(ctx, function, ast, 0);
                if (value.isKnownValue())
                    result = fold(module, function, ast, value);
                if (result.isKnownValue())
                    return result;

                ast.setType(module->boolType());
                unify(toType(module, value), ast, ctx);
                return fromNodeType(ast);
            }
            case ASTKind::And:
            case ASTKind::Or: {
                lhs = inferChild(ctx, function, ast, 0);
                rhs = inferChild(ctx, function, ast, 1);
                if (lhs.isKnownValue() && rhs.isKnownValue())
                    result = fold(module, function, ast, lhs, rhs);
                if (result.isKnownValue())
                    return result;

                lhs = toType(module, lhs), rhs = toType(module, rhs);
                ast.setType(module->boolType());
                unify(lhs, ast, ctx);
                unify(rhs, ast, ctx);
                return fromNodeType(ast);
            }

            // Arithmetic assignment expressions

            case ASTKind::AddEq:
            case ASTKind::SubEq:
            case ASTKind::MulEq:
            case ASTKind::DivEq:
            case ASTKind::RemEq:
            case ASTKind::ExpEq: {
                lhs = inferChild(ctx, function, ast, 0);
                rhs = inferChild(ctx, function, ast, 1);

                // We can't fold these operations either, so we skip to types.
                lhs = toType(module, lhs), rhs = toType(module, rhs);
                varType = module->varType(module->bottomNumberType(), module->topNumberType());
                ctx.ensureResolved(varType);
                // At this stage, we assume the lhs is a pointer to the place
                // this node reads and writes. And because lhs is both read and
                // written, we need to unify it onto our node, and vice versa,
                // resulting in an equality bound.
                unify(lhs.type(module), module->ptrType(Uninit, varType), ast, ctx);
                unify(module->ptrType(Own, varType), lhs.type(module), ast, ctx);
                unify(rhs, varType, ast, ctx);
                ast.setType(module->voidType());
                return fromType(module->voidType()); // These are still assignments, so they don't currently return a value.
            }

            // Bitwise assignment expressions

            case ASTKind::BitAndEq:
            case ASTKind::BitOrEq:
            case ASTKind::BitXorEq:
            case ASTKind::BitShlEq:
            case ASTKind::BitShrEq:
            case ASTKind::BitRolEq:
            case ASTKind::BitRorEq: {
                lhs = inferChild(ctx, function, ast, 0);
                rhs = inferChild(ctx, function, ast, 1);

                // We can't fold these operations either, so we skip to types.
                lhs = toType(module, lhs), rhs = toType(module, rhs);
                varType = module->varType(module->bottomNumberType(), module->topIntegerType());
                ctx.ensureResolved(varType);

                // At this stage, we assume the lhs is a pointer to the place
                // this node reads and writes. And because lhs is both read and
                // written, we need to unify it onto our node, and vice versa,
                // resulting in an equality bound.
                unify(lhs.type(module), module->ptrType(Uninit, varType), ast, ctx);
                unify(module->ptrType(Own, varType), lhs.type(module), ast, ctx);
                unify(rhs, varType, ast, ctx);
                ast.setType(module->voidType());
                return fromType(module->voidType()); // These are still assignments, so they don't currently return a value.
            }

            // Pre/post increment/decrement

            case ASTKind::PreIncr:
            case ASTKind::PreDecr:
            case ASTKind::PostIncr:
            case ASTKind::PostDecr: {
                value = inferChild(ctx, function, ast, 0);
                value = toType(module, value);

                ast.setType(module->varType(module->bottomNumberType(), module->topNumberType()));
                ctx.ensureResolved(ast.type());

                // At this stage, we assume the value is a pointer to the place
                // this node reads and writes. And because value is both read
                // and written, we need to unify it onto our node, and vice
                // versa, resulting in an equality bound.
                unify(value, module->ptrType(Uninit, ast.type()), ast, ctx);
                unify(module->ptrType(Own, ast.type()), value.type(module), ast, ctx);
                return fromNodeType(ast); // Unlike compound assignment, increment/decrements return a value.
            }

            // Operations on indexed containers

            case ASTKind::String:
                return fromType(naturalType(ast));

            case ASTKind::List: {
                if (hasSplat(ast)) {
                    varType = module->varType(ast);
                    ast.setType(varType);
                    ctx.ensureResolved(varType);
                    for (u32 i : indices(ast)) {
                        auto child = inferChild(ctx, function, ast, i);
                        if (ast.child(i).kind() == ASTKind::Splat)
                            ctx.constraints->constrainOrder(toType(module, child).type(module), varType);
                    }
                    return fromNodeType(ast);
                }

                varType = module->varType();
                ctx.ensureResolved(varType);
                if (ast.arity() == 0)
                    ast.setType(module->sliceType(varType));
                else
                    ast.setType(module->arrayType(varType, u32(ast.arity())));
                for (u32 i : indices(ast))
                    unify(inferChild(ctx, function, ast, i), varType, ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::GetIndex:
            case ASTKind::AddrIndex:
            case ASTKind::EnsureAddrIndex:
            case ASTKind::SetIndex:
            case ASTKind::GetIndices:
            case ASTKind::SetIndices: {
                bool isSet = ast.kind() == ASTKind::SetIndex || ast.kind() == ASTKind::SetIndices;

                lhs = inferChild(ctx, function, ast, 0);
                lhs = toType(module, lhs);
                lhsType = lhs.type(module);

                rhs = inferChild(ctx, function, ast, 1);
                if (isSet)
                    value = inferChild(ctx, function, ast, ast.arity() - 1);
                Type indexType = toType(module, rhs).type(module);

                varType = module->varType(ast);
                if (!isSet)
                    ctx.ensureResolved(varType);
                switch (ast.kind()) {
                    case ASTKind::GetIndex:
                    case ASTKind::GetIndices:
                        ast.setType(varType);
                        break;
                    case ASTKind::SetIndex:
                    case ASTKind::SetIndices:
                        ast.setType(module->voidType());
                        break;
                    case ASTKind::AddrIndex:
                    case ASTKind::EnsureAddrIndex:
                        ast.setType(module->ptrType(varType));
                        break;
                    default:
                        unreachable("Expected indexed access.");
                }

                if (isSet) {
                    Type initType = toType(module, value).type(module);
                    ctx.constraints->constrainOrder(initType, varType);
                }

                ctx.constraints->constrainOrder(lhsType, varType);
                ctx.constraints->constrainOrder(indexType, varType);
                return fromNodeType(ast);
            }

            case ASTKind::GetSlice:
            case ASTKind::SetSlice: {
                lhs = inferChild(ctx, function, ast, 0);
                if (!ast.child(1).missing()) {
                    auto low = inferChild(ctx, function, ast, 1);
                    if (low.isKnownValue())
                        assert(low.isKnownInteger());
                    else
                        unify(low, module->topIntegerType(), ast, ctx);
                }
                if (!ast.child(2).missing()) {
                    auto high = inferChild(ctx, function, ast, 2);
                    if (high.isKnownValue())
                        assert(high.isKnownInteger());
                    else
                        unify(high, module->topIntegerType(), ast, ctx);
                }

                if (ast.kind() == ASTKind::SetSlice)
                    rhs = inferChild(ctx, function, ast, 3);

                varType = module->varType();
                if (ast.kind() != ASTKind::SetSlice)
                    ctx.ensureResolved(varType);
                // Because we're potentially writing the result, we want to
                // allow uninit bases for SetSlice but not for GetSlice.
                auto sliceType = module->sliceType(ast.kind() == ASTKind::SetSlice ? Uninit : Unowned, varType);
                unify(toType(module, lhs), sliceType, ast, ctx);

                if (ast.kind() == ASTKind::SetSlice) {
                    // Even though we unified the base onto an uninit slice,
                    // we still want an initialized slice for the source.
                    unify(rhs, module->sliceType(varType), ast, ctx);
                    ast.setType(module->voidType());
                } else
                    ast.setType(sliceType);

                return fromNodeType(ast);
            }

            // Operations on types with fields

            case ASTKind::Splat: {
                value = inferChild(ctx, function, ast, 0);
                ast.setType(toType(module, value).type(module));
                return fromNodeType(ast);
            }

            case ASTKind::Tuple: {
                vec<Type> fieldTypes;

                if (hasSplat(ast)) {
                    varType = module->varType(ast);
                    ast.setType(varType);
                    ctx.ensureResolved(varType);
                    for (u32 i : indices(ast)) {
                        value = inferChild(ctx, function, ast, i);
                        if (ast.child(i).kind() == ASTKind::Splat)
                            ctx.constraints->constrainOrder(toType(module, value).type(module), varType);
                    }
                    return fromNodeType(ast);
                }

                for (u32 i : indices(ast)) {
                    value = inferChild(ctx, function, ast, i);
                    valueType = toType(module, value).type(module);
                    fieldTypes.push(module->varType());
                    ctx.ensureResolved(fieldTypes.back());
                    unify(valueType, fieldTypes.back(), ast, ctx);
                }
                ast.setType(module->tupleType(fieldTypes));
                return fromNodeType(ast);
            }

            case ASTKind::GetField:
            case ASTKind::AddrField:
            case ASTKind::EnsureAddrField:
            case ASTKind::SetField:
            case ASTKind::GetFields:
            case ASTKind::SetFields:
            case ASTKind::AddrFields: {
                bool isSet = ast.kind() == ASTKind::SetField || ast.kind() == ASTKind::SetFields;
                lhs = inferChild(ctx, function, ast, 0);
                lhs = toType(module, lhs);
                lhsType = lhs.type(module);

                if (isSet) {
                    rhs = inferChild(ctx, function, ast, ast.arity() - 1);
                    rhs = toType(module, rhs);
                    rhsType = rhs.type(module);
                }

                varType = module->varType(ast);
                if (!isSet)
                    ctx.ensureResolved(varType);

                switch (ast.kind()) {
                    case ASTKind::GetField:
                    case ASTKind::GetFields:
                    case ASTKind::AddrFields:
                        ast.setType(varType);
                        break;
                    case ASTKind::AddrField:
                    case ASTKind::EnsureAddrField:
                        ast.setType(module->ptrType(varType));
                        break;
                    case ASTKind::SetField:
                    case ASTKind::SetFields:
                        ast.setType(module->voidType());
                        break;
                    default:
                        unreachable("Invalid AST kind.");
                }

                ctx.constraints->constrainOrder(lhsType, varType);
                if (isSet)
                    ctx.constraints->constrainOrder(rhsType, varType);

                ctx.checkLater(ast);
                return fromNodeType(ast);
            }

            case ASTKind::Length: {
                value = inferChild(ctx, function, ast, 0);
                ast.setType(module->varType(ast, module->bottomNumberType(), module->topIntegerType()));
                ctx.ensureResolved(ast.type());
                ctx.constraints->constrainOrder(value.type(module), ast.type());
                return fromNodeType(ast);
            }

            case ASTKind::SizeOf: {
                ast.setType(module->varType(module->bottomNumberType(), module->topIntegerType()));
                ctx.ensureResolved(ast.type());
                return fromNodeType(ast);
            }

            // Operations involving pointers

            case ASTKind::AddressOf: {
                value = inferChild(ctx, function, ast, 0);
                valueType = toType(module, value).type(module);
                ast.setType(module->ptrType(eliminateRange(valueType)));
                return fromNodeType(ast);
            }

            case ASTKind::Deref: {
                value = inferChild(ctx, function, ast, 0);
                valueType = toType(module, value).type(module);
                ast.setType(module->varType());
                ctx.ensureResolved(ast.type());
                unify(valueType, module->ptrType(ast.type()), ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::New: {
                if (ast.child(0).missing()) {
                    // Uninitialized allocation.
                    assert(ast.type().isPtr());
                    assert(ast.type().asPtr().isOwn());
                    assert(ast.type().asPtr().isUninit());
                    return fromNodeType(ast);
                }
                value = inferChild(ctx, function, ast, 0);
                valueType = toType(module, value).type(module);
                if (ast.child(0).kind() != ASTKind::Construct) {
                    // If we were allocating the result of a constructor call,
                    // then we should already be using its type from the
                    // resolution phase.
                    ast.setType(module->ptrType(Own, varType = module->varType()));
                    ctx.ensureResolved(ast.type());
                }
                unify(valueType, ast.type().asPtr().elementType(), ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::NewArray: {
                // Should have been set by resolution pass.
                assert(ast.type().isSlice());
                assert(ast.type().asSlice().isOwn());
                assert(ast.type().asSlice().isUninit());
                if (ast.type().asSlice().elementType().isVar())
                    ctx.ensureResolved(ast.type());

                value = inferChild(ctx, function, ast, 0);
                valueType = toType(module, value).type(module);
                unify(valueType, module->topIntegerType(), ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::Del: {
                inferChild(ctx, function, ast, 0); // Any type is fine, `del` is just a no-op if it's not an owning pointer.
                ast.setType(module->voidType());
                return fromNodeType(ast);
            }

            // Operations involving functions

            case ASTKind::Call:
            case ASTKind::CallMethod: {
                ast.setType(module->varType(ast));
                ctx.ensureResolved(ast.type());
                bool splat = hasSplat(ast);
                bool indirect = ast.child(0).kind() != ASTKind::ResolvedFunction && !isOverloadedFunction(function, ast.child(0));
                vec<TypeIndex> indirectArgs;
                u32 args = 0;
                for (u32 i = 1; i < ast.arity(); i ++) {
                    if (isGenericTypeExpression(ast.child(i)))
                        inferChild(ctx, function, ast, i);

                    auto arg = inferChild(ctx, function, ast, i);
                    if (!isTypeParameter(function, ast.child(i))) {
                        auto argType = toType(module, arg).type(module);
                        if (indirect && !splat) {
                            auto var = module->varType();
                            unify(argType, var, ast, ctx);
                            indirectArgs.push(var.index);
                        }
                        ctx.constraints->constrainOrder(argType, ast.type());
                        args ++;
                    }
                }
                if (!isOverloadedFunction(function, ast.child(0))) {
                    if (ast.child(0).kind() != ASTKind::ResolvedFunction || !ast.child(0).resolvedFunction()->isGeneric) {
                        auto func = inferChild(ctx, function, ast, 0);
                        auto funcType = toType(module, func).type(module);
                        ctx.constraints->constrainOrder(funcType, ast.type());
                        if (indirect && !splat) {
                            auto inferredFunc = module->funType(ast.type(), indirectArgs);
                            unify(funcType, inferredFunc, ast, ctx);
                        }
                    } else {
                        // If we are calling a known generic function, then we
                        // shouldn't invite its generic signature into the
                        // constraint graph. But we also probably shouldn't
                        // instantiate it this early. So we just add an
                        // arbitrary constraint to ensure the call is still
                        // refined.
                        ctx.constraints->constrainOrder(module->voidType(), ast.type());
                    }
                }
                if (args == 0)
                    ctx.constraints->constrainOrder(module->voidType(), ast.type());
                return fromNodeType(ast);
            }

            // Casts and constructors

            case ASTKind::Construct: {
                auto type = expand(ast.type());

                // We should already have a concrete type from name resolution.
                // Note: this will break if we ever add some kind of decltype()
                // feature and allow it to return non-concrete types. Probably
                // other stuff will break if this happens too.
                assert(!type.isVar());

                // If the constructor has a splat, then we defer this until
                // refinement.

                if (hasSplat(ast)) {
                    auto varType = module->varType(ast);
                    ctx.ensureResolved(varType);
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        value = inferChild(ctx, function, ast, i);
                        if (ast.child(i).kind() == ASTKind::Splat)
                            ctx.constraints->constrainOrder(toType(module, value).type(module), varType);
                    }
                    return fromNodeType(ast);
                }

                // Construction nodes are split between two main cases.
                //
                // First, for user-defined struct/named types, values can be
                // constructed based on their internal structure and fields. We
                // typecheck these as if passing parameters to a call.
                //
                // Otherwise, for other primitive types, we have a mess of
                // special cases to check for, for every permitted explicit
                // cast between types in the language.
                //
                // Since we know the type up front, in most cases we can learn
                // nontrivial type constraints by unification during this pass.
                // But we also need to revisit this node later to ensure that
                // we did end up with valid arguments when all's said and done
                // in some particular cases.

                if (type.isNum() || type == Char) {
                    // We check later here because we can't unify against
                    // Char | Number.
                    type_assert(ast.arity() == 2);
                    inferChild(ctx, function, ast, 1);
                    ctx.checkLater(ast);
                    return fromNodeType(ast);
                }

                if (type.isPtr() || type.isSlice()) {
                    // We check later here because we don't want to force our
                    // input into any one particular kind of pointer or
                    // slice type too early.
                    type_assert(ast.arity() == 2);
                    type_assert(ast.child(1).kind() != ASTKind::Splat);
                    inferChild(ctx, function, ast, 1);
                    ctx.checkLater(ast);
                    return fromNodeType(ast);
                }

                if (type.isNamed()) {
                    // Named types can be constructed with a single parameter.

                    if (ast.arity() == 1) {
                        type_assert(type.asNamed().innerType() == Void);
                        return fromNodeType(ast);
                    }

                    type_assert(ast.arity() == 2);
                    type_assert(ast.child(1).kind() != ASTKind::Splat);
                    value = inferChild(ctx, function, ast, 1);
                    unify(value, type.asNamed().innerType(), ast, ctx);
                    return fromNodeType(ast);
                }

                if (type.isTuple()) {
                    // Tuple types can be constructed with exactly as many
                    // parameters as they have members.

                    type_assert(ast.arity() == type.asTuple().count() + 1);
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        value = inferChild(ctx, function, ast, i);
                        unify(value, type.asTuple().fieldType(i - 1), ast, ctx);
                    }
                    return fromNodeType(ast);
                }

                if (type.isStruct()) {
                    // Struct types can be constructed with exactly as many
                    // parameters as they have members.

                    if (ast.arity() != type.asStruct().count() + 1)
                        type_error("Incorrect number of parameters for constructor ", ast);
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        value = inferChild(ctx, function, ast, i);
                        unify(value, type.asStruct().fieldType(i - 1), ast, ctx);
                    }
                    return fromNodeType(ast);
                }

                type_error("Invalid constructor call '", ast, "' for type '", type, "'.");
            }

            // Assignment

            case ASTKind::Store: {
                lhs = inferChild(ctx, function, ast, 0);
                assert(!lhs.isKnownValue());
                rhs = inferChild(ctx, function, ast, 1);
                lhsType = eliminateRange(toType(module, lhs).type(module));
                rhsType = eliminateRange(toType(module, rhs).type(module));
                unify(module->ptrType(Own, rhsType), lhsType, ast, ctx);
                ast.setType(module->voidType());
                return fromNodeType(ast);
            }

            case ASTKind::Assign: {
                lhs = inferChild(ctx, function, ast, 0);
                assert(!lhs.isKnownValue());
                rhs = inferChild(ctx, function, ast, 1);
                unify(rhs, toType(module, lhs).type(module), ast, ctx);
                ast.setType(module->voidType());
                return fromType(module->voidType());
            }

            // Declarations

            case ASTKind::ConstVarDecl: {
                // We evaluated constant variable declarations earlier.
                ast.setType(module->voidType());
                return fromType(module->voidType());
            }

            case ASTKind::Bind: {
                ctx.ensureResolved(ast.type());
                unify(value = inferChild(ctx, function, ast, 1), ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::VarDecl: {
                ctx.ensureResolved(ast.type()); // Type variable from resolution pass.

                if (ast.child(2).kind() != ASTKind::Missing && ast.child(2).kind() != ASTKind::Uninit)
                    unify(value = inferChild(ctx, function, ast, 2), ast, ctx);

                // Resolve the pattern if there is a nontrivial one.
                if (ast.child(1).kind() != ASTKind::Missing
                    && ast.child(1).kind() != ASTKind::Local
                    && ast.child(1).kind() != ASTKind::Global
                    && ast.child(1).kind() != ASTKind::Capture
                    && ast.child(1).kind() != ASTKind::Uninit) {
                    assert(!ast.child(2).missing());
                    varType = module->varType(ast);
                    unify(value, varType, ast, ctx);
                    ctx.constraints->constrainOrder(inferPattern(ctx, function, module->invalidType(), ast.child(1)), varType);
                    ctx.constraints->constrainOrder(ast.type(), varType);
                }
                return fromType(module->voidType());
            }

            case ASTKind::StructDecl:
            case ASTKind::StructCaseDecl:
            case ASTKind::UnionDecl:
            case ASTKind::UnionCaseDecl: {
                // We skip the first child since it's just the name. Really,
                // the only reason we are typechecking these constructs is to
                // process any associated constant declarations they contain.
                for (u32 i = 2; i < ast.arity(); i ++) if (ast.child(i).kind() != ASTKind::VarDecl)
                    inferChild(ctx, function, ast, i);
                return fromType(module->voidType());
            }

            case ASTKind::GenericNamedDecl:
            case ASTKind::GenericStructDecl:
            case ASTKind::GenericUnionDecl: {
                // For these, we just return void - currently we assume they
                // don't have any associated constants.
                // TODO: Relax this, it should be possible.
                return fromType(module->voidType());
            }

            case ASTKind::AliasDecl:
            case ASTKind::NamedDecl:
            case ASTKind::NamedCaseDecl:
            case ASTKind::GenericFunDecl: {
                // Shouldn't have anything to do.
                return fromType(module->voidType());
            }

            case ASTKind::FunDecl: {
                evaluateConstants(module, ast.function());

                auto name = ast.child(1).variable();
                for (AST param : ast.child(2)) {
                    if (param.kind() != ASTKind::VarDecl)
                        continue;
                    if (!param.child(2).missing()) {
                        auto paramValue = inferChild(ctx, ast.function(), param, 2);
                        unify(paramValue, param.type(), ast, ctx);
                    }
                }
                Type funType = ast.type();
                if (!funType.isConcrete())
                    ctx.ensureResolved(ast.type());
                assert(funType.isFunc());
                Type returnType = funType.asFunc().returnType();
                if (!ast.child(4).missing()) { // If we're a stub function, we don't need to do anything.
                    inferChild(ctx, ast.function(), ast, 4);
                    addImplicitReturns(ctx, returnType, ast, ast.child(4), { ast, 4 });
                }

                if (ast.function()->captures.size())
                    ctx.closuresToFinalize->push(ast.function());

                return fromType(module->voidType());
            }

            // Control statements

            case ASTKind::Yield:
            case ASTKind::Return: {
                ast.setType(module->bottomType());
                Type funType = function->type();
                assert(funType.isFunc());
                valueType = ast.child(0).missing() ? module->voidType() : toType(module, inferChild(ctx, function, ast, 0)).type(module);
                if (ast.kind() == ASTKind::Yield) {
                    assert(function->isCoroutine);
                    assert(function->type().asFunc().isCoroutine());
                }
                unify(valueType, funType.asFunc().returnType(), ast, ctx);
                return fromType(module->bottomType());
            }

            case ASTKind::While: {
                lhs = inferChild(ctx, function, ast, 0);
                unify(lhs, module->boolType(), ast, ctx);
                inferChild(ctx, function, ast, 1);
                ast.setType(module->voidType());
                return fromNodeType(ast);
            }

            case ASTKind::For:
            case ASTKind::ForExpr:
            case ASTKind::SplatForExpr: {
                ast.setType(module->varType(ast));
                for (u32 i = 0; i < ast.arity() - 1; i ++)
                    inferLoopBinding(ctx, function, ast, i);
                return fromNodeType(ast);
            }

            case ASTKind::If: {
                lhs = inferChild(ctx, function, ast, 0);
                unify(lhs, module->boolType(), ast, ctx);
                inferChild(ctx, function, ast, 1);
                ast.setType(module->voidType());
                return fromNodeType(ast);
            }

            case ASTKind::IfElse: {
                auto cond = inferChild(ctx, function, ast, 0);
                unify(cond, module->boolType(), ast, ctx);
                inferChild(ctx, function, ast, 1);
                inferChild(ctx, function, ast, 2);
                ast.setType(module->voidType());
                return fromNodeType(ast);
            }

            case ASTKind::Ternary: {
                auto cond = inferChild(ctx, function, ast, 0);
                unify(cond, module->boolType(), ast, ctx);
                lhs = inferChild(ctx, function, ast, 1);
                rhs = inferChild(ctx, function, ast, 2);

                ast.setType(module->varType());
                ctx.ensureResolved(ast.type());
                unify(lhs, ast, ctx);
                unify(rhs, ast, ctx);
                return fromNodeType(ast);
            }

            case ASTKind::Then: {
                inferChild(ctx, function, ast, 0);
                inferChild(ctx, function, ast, 1);
                ast.setType(module->voidType());
                return fromNodeType(ast);
            }

            case ASTKind::Break:
            case ASTKind::Continue:
                ast.setType(module->voidType());
                return fromNodeType(ast);

            case ASTKind::Multibreak:
                ast.setType(module->voidType());
                for (u32 i = 0; i < ast.arity(); i ++)
                    inferChild(ctx, function, ast, i);
                return fromNodeType(ast);

            case ASTKind::Match:
                value = inferChild(ctx, function, ast, 0);
                valueType = toType(module, value).type(module);
                varType = module->varType(ast);
                unify(value, varType, ast, ctx);
                for (u32 i = 1; i < ast.arity(); i ++) {
                    // We pass invalid type because we don't know, without
                    // inspecting the pattern, what the target type is. We bridge
                    // the gap between the input expression and the pattern during
                    // later refinement.
                    AST matchCase = ast.child(i);
                    if (!matchCase.child(0).missing()) {
                        Type patternType = inferPattern(ctx, function, module->invalidType(), matchCase.child(0));
                        ctx.constraints->constrainOrder(patternType, varType);
                    }
                    inferChild(ctx, function, matchCase, 1);
                    matchCase.setType(module->voidType());
                }
                ctx.constraints->constrainOrder(valueType, varType);
                ctx.ensureResolved(varType);
                ast.setType(module->voidType());
                return fromNodeType(ast);

            case ASTKind::Case:
                unreachable("Should have been inferred by match.");

            case ASTKind::Is: {
                value = inferChild(ctx, function, ast, 0);
                valueType = toType(module, value).type(module);
                varType = module->varType(ast);
                unify(value, varType, ast, ctx);
                Type patternType = inferPattern(ctx, function, module->invalidType(), ast.child(1));
                ctx.constraints->constrainOrder(patternType, varType);
                ctx.constraints->constrainOrder(valueType, varType);
                ctx.ensureResolved(varType);
                ast.setType(module->boolType());
                return fromNodeType(ast);
            }

            case ASTKind::Namespace:
                // Nothing to do, but we do need to explore the contents.
                return infer(ctx, function, ast.child(1));

            case ASTKind::Do:
            case ASTKind::TopLevel: {
                result = fromType(module->voidType());
                for (auto i : indices(ast))
                    result = inferChild(ctx, function, ast, i);
                ast.setType(toType(module, result).type(module));
                if (ast.kind() == ASTKind::TopLevel)
                    ctx.checkLater(ast);
                return fromNodeType(ast);
            }

            default:
                unreachable("Unimplemented type inference for node '", ast, "'.");
        }
    }

    enum RefinementResult {
        RefineSuccess,
        RefineFailure,
        NotEnoughInformation
    };

    Type dereferenceIfPointer(Module* module, Type type, bool allowUninit) {
        type = expand(type);
        if (type.kind() == TypeKind::Pointer) {
            if (type.asPtr().isUninit() && !allowUninit)
                type_error("Tried to dereference uninitialized pointer type ", type);
            return type.asPtr().elementType();
        }
        if (type.isVar()) {
            Type result = expand(canonicalTypeInBounds(type.types, type.asVar().lowerBound(), type.asVar().upperBound()));
            if (result.kind() == TypeKind::Pointer) {
                if (result.asPtr().isUninit() && !allowUninit)
                    type_error("Tried to dereference uninitialized pointer type ", result);
                return expand(result.asPtr().elementType());
            }
        }
        return type;
    }

    Type tryGetElementTypeOf(Module* module, Type type, bool allowUninit) {
        if (type.kind() == TypeKind::Array)
            return expand(type.asArray().elementType());
        if (type.kind() == TypeKind::Slice) {
            if (type.asSlice().isUninit() && !allowUninit)
                type_error("Tried to access uninitialized slice type ", type);
            return expand(type.asSlice().elementType());
        }
        if (type.isVar()) {
            Type result = expand(canonicalTypeInBounds(type.types, type.asVar().lowerBound(), type.asVar().upperBound()));
            if (result.kind() == TypeKind::Array)
                return expand(result.asArray().elementType());
            if (result.kind() == TypeKind::Slice) {
                if (result.asSlice().isUninit() && !allowUninit)
                    type_error("Tried to access uninitialized slice type ", result);
                return expand(result.asSlice().elementType());
            }
            result = concreteType(module, type);
            if (result.kind() == TypeKind::Array)
                return expand(result.asArray().elementType());
            if (result.kind() == TypeKind::Slice) {
                if (result.asSlice().isUninit() && !allowUninit)
                    type_error("Tried to access uninitialized slice type ", result);
                return expand(result.asSlice().elementType());
            }
        }
        return module->invalidType();
    }

    RefinementResult refinePattern(InferenceContext& ctx, Function* function, Type input, AST pattern) {
        auto unifyOrDereference = [&](Type pattern, Type input, AST ast) {
            // This is basically just unify, but it'll try automatically
            // dereferencing the input if it would otherwise fail.

            if (canUnify(pattern, input, ast)) {
                unify(pattern, input, ast, ctx);
                return;
            }

            Type base = dereferenceIfPointer(ast.module, expand(input), true);
            if (base.index != input.index && canUnify(pattern, base, ast))
                unify(pattern, base, ast, ctx);
            else
                type_error("Failed to unify ", pattern, " onto ", input, " in pattern ", ast);
        };
        auto unifyOrDereferenceInPlace = [&](Type pattern, Type input, AST ast) {
            // This is basically just unify, but it'll try automatically
            // dereferencing the input if it would otherwise fail.

            Type base = dereferenceIfPointer(ast.module, expand(input), true);
            if (canUnify(pattern, base, ast))
                unifyInPlace(pattern, input, ast);
            else
                type_error("Failed to unify ", pattern, " onto ", input, " in pattern ", ast);
        };
        Module* module = pattern.module;
        switch (pattern.kind()) {
            case ASTKind::Int:
                unifyOrDereference(naturalType(module, makeSigned(module, pattern.intConst())), input, pattern);
                return RefineSuccess;
            case ASTKind::Unsigned:
                unifyOrDereference(naturalType(module, makeUnsigned(module, pattern.uintConst())), input, pattern);
                return RefineSuccess;
            case ASTKind::Float:
                unifyOrDereference(naturalType(module, makeFloat(module, pattern.floatConst())), input, pattern);
                return RefineSuccess;
            case ASTKind::Bool:
                unifyOrDereference(module->boolType(), input, pattern);
                return RefineSuccess;
            case ASTKind::Char:
                unifyOrDereference(module->charType(), input, pattern);
                return RefineSuccess;
            case ASTKind::String:
                unifyOrDereference(naturalType(pattern), input, pattern);
                return RefineSuccess;

            case ASTKind::VarDecl:
                // This is a little funky. In most patterns, we do "reverse"
                // unification, so a Cons(x, xs) pattern will unify onto a
                // List input for instance. But this doesn't actually model
                // the dataflow, since the input is really flowing into the
                // pattern variables, which can lead to issues where pattern
                // variables aren't refined sufficiently. So, we do "normal"
                // unification direction for any bare pattern variables, but
                // keep the "reverse" unification if the type is explicitly
                // specified. In the case that the type is explicitly specified
                // the variable's type should already be known, so the
                // unification is only for the input's benefit anyway.

                if (pattern.child(0).missing())
                    unifyOrDereference(input, pattern.type(), pattern);
                else
                    unifyOrDereference(pattern.type(), input, pattern);
                return RefineSuccess;

            case ASTKind::Splat:
                return refinePattern(ctx, function, input, pattern.child(0));

            case ASTKind::Construct:
                // We know the type of the aggregate statically, so we already
                // propagated the field types down to subpatterns during
                // earlier inference. All we need to know at this stage is that
                // our input actually matches the nominal type.
                unifyOrDereference(pattern.type(), input, pattern);
                return RefineSuccess;

            case ASTKind::Tuple: {
                if (!input.isTuple())
                    input.concretify();
                input = expand(input);
                type_assert(input.isTuple());
                auto tupleType = input.asTuple();
                for (u32 i = 0; i < pattern.arity(); i ++) {
                    if (pattern.child(i).kind() == ASTKind::Splat) {
                        vec<TypeIndex> subTuple;
                        for (u32 j = i; j < pattern.arity(); j ++)
                            subTuple.push(tupleType.fieldTypeIndex(j));
                        refinePattern(ctx, function, module->tupleType(subTuple), pattern.child(i));
                        return RefineSuccess;
                    }
                    refinePattern(ctx, function, tupleType.fieldType(i), pattern.child(i));
                }
                return RefineSuccess;
            }

            case ASTKind::List: {
                unify(input, pattern.type(), pattern, ctx);

                // Kind of like for constructor patterns, we already defined a
                // slice type for this pattern and propagated its constraints
                // down through the case body. So as long as we unify onto the
                // overall pattern type, we're good.
                return RefineSuccess;
            }

            case ASTKind::Typename:
            case ASTKind::GlobalTypename:
            case ASTKind::TypeField:
            case ASTKind::PtrType:
            case ASTKind::SliceType:
            case ASTKind::ArrayType:
            case ASTKind::TupleType:
            case ASTKind::FunType:
            case ASTKind::GenericInst: {
                Type type = evaluateType(module, function, pattern);
                if (canUnify(type, input, pattern))
                    return RefineSuccess;
                if (expand(input).isPtr())
                    return canUnify(type, expand(input).asPtr().elementType(), pattern) ? RefineSuccess : RefineFailure;
                return RefineFailure;
            }

            default:
                unreachable("Invalid pattern node ", pattern);
        }
    }

    void clearTypes(AST ast) {
        if (ast.isLeaf())
            return;
        ast.setType(InvalidType);
        for (AST child : ast)
            clearTypes(child);
    }

    Type instantiateSignature(AST newDecl, maybe<u32> variadicParameters) {
        Module* module = newDecl.module;
        AST returnExpr = newDecl.child(0);
        AST parameters = newDecl.child(2);
        Scope* newScope = newDecl.scope();
        Function* newFunction = newScope->function;
        vec<Type> typeParameters;
        clearTypes(parameters);
        clearTypes(returnExpr);
        for (AST child : parameters) if (child.kind() == ASTKind::AliasDecl) {
            child.setType(module->varType());
            child.child(0).varInfo(newScope->function).type = child.typeIndex();
            child.child(0).varInfo(newScope->function).decl = child.node;
        }

        vec<TypeIndex> parameterTypes;
        vec<IndexedAST> additionalParameters;
        for (u32 i = 0; i < parameters.arity(); i ++) {
            if (parameters.child(i).kind() == ASTKind::AliasDecl) {
                newFunction->typeParameterDecls.push(parameters.child(i).node);
                continue;
            }
            assert(parameters.child(i).kind() == ASTKind::VarDecl);
            parameters.setChild(i, resolveNode(newScope, parameters, parameters.child(i)));
            if (i == parameters.arity() - 1 && variadicParameters) {
                for (u32 j = 0; j < *variadicParameters; j ++) {
                    auto var = module->addTempNode(newFunction);
                    additionalParameters.push(module->add(ASTKind::VarDecl, parameters.indexedChild(i).origin(), newScope, InvalidType, module->clone(parameters.child(i).indexedChild(0)), var, Missing).reconstituteOrigin());
                }
                break;
            }
            parameterTypes.push(parameters.child(i).typeIndex());
            if (!parameters.child(i).child(1).missing())
                parameters.child(i).child(1).varInfo(newScope->function).type = parameters.child(i).typeIndex();
        }

        if (variadicParameters) {
            vec<IndexedAST> vars;
            vec<TypeIndex> varTypes;
            for (u32 i = 0; i < additionalParameters.size(); i ++) {
                additionalParameters[i] = resolveNode(newScope, parameters, additionalParameters[i]).reconstituteOrigin();
                vars.push(additionalParameters[i].indexedChild(1));
                varTypes.push(additionalParameters[i].typeIndex());
            }
            parameterTypes.append(varTypes);
            vec<IndexedAST> previousChildren;
            for (u32 i = 0; i < parameters.arity() - 1; i ++)
                previousChildren.push(parameters.indexedChild(i));
            auto lastDecl = parameters.indexedChild(parameters.arity() - 1);
            auto tupleType = module->tupleType(varTypes);
            newDecl.setChild(4, module->add(ASTKind::Do, newDecl.childOrigin(4), newScope, InvalidType,
                module->add(ASTKind::VarDecl, lastDecl.origin(), newScope, InvalidType, Missing, lastDecl.indexedChild(1),
                    module->add(ASTKind::Tuple, lastDecl.origin(), newScope, tupleType, vars).reconstituteOrigin()).reconstituteOrigin(),
                newDecl.indexedChild(4)));
            newDecl.setChild(2, module->add(ASTKind::Tuple, parameters.origin(), parameters.scope(), parameters.typeIndex(), previousChildren, additionalParameters).reconstituteOrigin());
        }

        newDecl.setChild(0, resolveNode(newScope, newDecl, newDecl.child(0)));
        Type returnType = newDecl.child(0).missing() ? module->varType() : evaluateType(module, newScope->function, newDecl.child(0));
        auto builder = FunctionBuilder(module->types, newFunction, returnType, parameterTypes);
        if (newFunction->isCoroutine)
            builder.setCoroutine();
        return builder.build(module->types);
    }

    Scope* functionDefiningParent(Scope* defScope, Scope* scope) {
        // Kind of unfortunately, we have to add a discriminator to function
        // instantiations based on the scope they are instantiated from, since
        // they're allowed to look up method definitions from the caller's
        // context. To minimize the amount of duplication, we try and keep the
        // number of distinct scope origins to a minimum.

        // First, we find the lexical parent of the scope the function was
        // instantiated in.
        Module* defModule = defScope->module;
        Scope* defRoot = defScope;
        while (!defRoot->definesFunctions && defRoot->kind != ScopeKind::TopLevel)
            defRoot = defRoot->parent;

        // Next, if the caller scope is from the same module, we see if it has
        // the same root.
        Scope* instParentScope = nullptr;
        bool hasMultipleInstParents = false;
        Scope* root = scope;
        instParentScope = root->instParent ? root : nullptr;
        while (!root->definesFunctions && root->kind != ScopeKind::TopLevel) {
            root = root->parent;
            if (root->instParent) {
                if (instParentScope)
                    hasMultipleInstParents = true;
                else
                    instParentScope = root;
            }
        }

        // If the callee doesn't have a custom instParent, then we should just
        // use its nearest scope.
        if (!instParentScope)
            return root;

        // If our caller and callee have the same root, and there weren't
        // multiple instParents along the path to the root, then we can just
        // reuse the same instParent as our caller.
        if (!hasMultipleInstParents && root == defRoot)
            return instParentScope->instParent;

        // Otherwise, we have to conservatively use the scope that defined
        // the instParent.
        return instParentScope;
    }

    void gatherResolvedFunctions(vec<u32>& indices, Function* self, ChangePosition bodyPos) {
        // This is pretty gross, since we have to walk the whole function body
        // again just to find the resolved functions. In theory we could build
        // this list as we go, but it gets kind of complicated since functions
        // can be resolved during name resolution or typechecking. It's also
        // important that we do this in a deterministic order, and relying on
        // constraint graph checking being done in a deterministic order
        // (necessary for the order of function resolution to also be
        // deterministic) is probably too tight of a constraint.
        AST body = bodyPos.current();
        if (body.kind() == ASTKind::ResolvedFunction) {
            Function* func = body.resolvedFunction();
            while (func->isInstantiation && func->forward)
                func = func->forward;
            if (func != body.resolvedFunction())
                bodyPos.replaceWith(body.module->add(ASTKind::ResolvedFunction, func));
            if (func != self)
                indices.push(func->globalIndex);
        }
        if (!body.isLeaf()) for (u32 i : ::indices(body))
            gatherResolvedFunctions(indices, self, { body, i });
    }

    struct RealCallProxy {
        AST ast;

        inline RealCallProxy(AST ast_in):
            ast(ast_in) {}

        inline Type returnType(InferenceContext& ctx) {
            return expand(inferredType(ctx, ast.function(), ast));
        }

        inline Type argumentType(InferenceContext& ctx, u32 i) {
            return expand(inferredType(ctx, ast.function(), ast.child(i + 1)));
        }

        inline Type calleeType(InferenceContext& ctx) {
            return expand(inferredType(ctx, ast.function(), ast.child(0)));
        }

        inline u16 arity() const {
            return ast.arity() - 1;
        }

        inline Scope* scope() const {
            return ast.scope();
        }

        constexpr static bool hasArgumentNodes = true;

        inline IndexedAST argumentNode(u32 i) {
            return ast.indexedChild(i + 1);
        }

        inline IndexedAST locationNode() {
            return ast.reconstituteOrigin();
        }

        inline Module* module() const {
            return ast.module;
        }

        inline void replaceVarArgs(u32 count, IndexedAST tuple) {
            ast.setArity(ast.arity() - count + 1);
            ast.setChild(ast.arity() - 1, tuple);
        }

        inline bool knownMethodCall() const {
            return ast.kind() == ASTKind::CallMethod;
        }

        inline IndexedAST calleeNode() {
            return ast.indexedChild(0);
        }

        inline Function* callee() {
            assert(ast.child(0).kind() == ASTKind::ResolvedFunction);
            return ast.child(0).resolvedFunction();
        }

        inline Overloads* overloads() {
            assert(isOverloadedFunction(ast.function(), ast.child(0)));
            return ast.child(0).resolvedOverloads();
        }

        inline void resolveCallee(AST resolved) {
            ast.setChild(0, resolved);
        }
    };

    struct EnsureFunctionProxy {
        AST ast;
        FunctionType funType;

        inline EnsureFunctionProxy(AST ast_in, FunctionType funType_in):
            ast(ast_in), funType(funType_in) {}

        inline Type returnType(InferenceContext& ctx) {
            return funType.returnType();
        }

        inline Type argumentType(InferenceContext& ctx, u32 i) {
            return funType.parameterType(i);
        }

        inline Type calleeType(InferenceContext& ctx) {
            return funType;
        }

        inline u16 arity() const {
            return funType.parameterCount();
        }

        inline Scope* scope() const {
            return ast.scope();
        }

        constexpr static bool hasArgumentNodes = false;

        inline IndexedAST locationNode() {
            return ast.reconstituteOrigin();
        }

        inline Module* module() const {
            return ast.module;
        }

        inline bool knownMethodCall() const {
            return ast.kind() == ASTKind::CallMethod;
        }

        inline IndexedAST calleeNode() {
            return ast.indexedChild(0);
        }

        inline Function* callee() {
            assert(ast.child(0).kind() == ASTKind::ResolvedFunction);
            return ast.child(0).resolvedFunction();
        }

        inline Overloads* overloads() {
            assert(isOverloadedFunction(ast.function(), ast.child(0)));
            return ast.child(0).resolvedOverloads();
        }

        inline void resolveCallee(AST resolved) {
            ast.setChild(0, resolved);
        }
    };

    template<typename CallProxy>
    Function* instantiate(InferenceContext& ctx, Function* parent, Function* generic, CallProxy call) {
        Module* module = generic->module;

        // The first key we create involves our signature and our scope. If we
        // instantiated this generic with the same types and in the same scope,
        // then we can safely use the previous version without typechecking a
        // new instantiation.
        Scope* methodScope = functionDefiningParent(module->node(generic->decl).scope(), call.scope());
        u32 numNonTypeParameters = 0;
        if constexpr (CallProxy::hasArgumentNodes) for (u32 i = 0; i < call.arity(); i ++) {
            if (!isTypeParameter(parent, call.argumentNode(i)))
                numNonTypeParameters ++;
        } else
            numNonTypeParameters = call.arity();

        TypeIndex variadicType = Limits::InvalidType;
        auto genericType = module->type(generic->genericType).asFunc();
        u32 variadicParameters = numNonTypeParameters - (genericType.parameterCount() - 1);
        // if (generic->isVariadic) {
        //     u32 nonTypeParameterIndex = 0;
        //     vec<TypeIndex> varargs;
        //     vec<IndexedAST> args;
        //     for (u32 i = 0; i < call.arity(); i ++) {
        //         if constexpr (CallProxy::hasArgumentNodes) if (isTypeParameter(parent, call.argumentNode(i)))
        //             continue;
        //         if (nonTypeParameterIndex >= genericType.parameterCount() - 1) {
        //             auto dest = genericType.parameterType(genericType.parameterCount() - 1);
        //             if (dest.isConcrete())
        //                 varargs.push(dest.index);
        //             else {
        //                 Type varargType = call.argumentType(ctx, i);
        //                 if (!varargType.isConcrete() || varargType.isRange()) {
        //                     auto varType = module->varType();
        //                     unify(varargType, varType, call.locationNode(), ctx);
        //                     varargType = varType;
        //                 }
        //                 // if (!varargType.isConcrete() || varargType.isRange())
        //                 //     varargType = canonicalTypeInBounds(module->types, lowerBound(varargType), upperBound(varargType));
        //                 varargs.push(varargType.index);
        //             }
        //             if constexpr (CallProxy::hasArgumentNodes)
        //                 args.push(call.argumentNode(i));
        //         }
        //         nonTypeParameterIndex ++;
        //     }
        //     variadicType = module->tupleType(varargs).index;
        //     numNonTypeParameters -= varargs.size() - 1;
        //     if constexpr (CallProxy::hasArgumentNodes) {
        //         IndexedAST tuple = call.module()->add(ASTKind::Tuple, span(args[0].origin(), args.back().origin()), call.scope(), variadicType, args).reconstituteOrigin();
        //         call.replaceVarArgs(args.size(), tuple);
        //     }
        // }

        SignatureKey key = SignatureKey::create(numNonTypeParameters, methodScope);

        // TODO: Add an alternate path for the case that we explicitly specify
        // all type parameters. In that case, we would know all generic types
        // in the function's signature will derive from those parameters, so we
        // can more accurately cache.
        Type expectedReturnType = call.returnType(ctx);
        vec<TypeIndex> argumentTypes;
        key.setReturnType(packedBoundsFor(expectedReturnType));
        u32 nonTypeParameterIndex = 0;
        for (u32 i = 0; i < call.arity(); i ++) {
            if constexpr (CallProxy::hasArgumentNodes)
                if (isTypeParameter(parent, call.argumentNode(i)))
                    continue;
            Type type = call.argumentType(ctx, i);
            argumentTypes.push(type.index);
            if (type.isVar())
                key.setParameterType(nonTypeParameterIndex ++, packedBoundsFor(module->type(argumentTypes.back())));
            else
                key.setParameterType(nonTypeParameterIndex ++, packedBoundsFor(type.cloneExpand()));
        }
        key.computeHash();

        if UNLIKELY(config::verboseInstantiation)
            println("[TYPE]\tGoing to instantiate generic function ", generic, " with signature key ", SignatureKeyLogger { module->types, key });

        if (generic->instantiations) {
            auto it = generic->instantiations->find(key);
            if (it != generic->instantiations->end()) {
                if UNLIKELY(config::verboseInstantiation)
                    println("[TYPE]\tTried to instantiate ", generic, " for signature ", SignatureKeyLogger { module->types, key }, ", using existing version with signature ", it->value->type());
                return it->value;
            }
        }

        AST oldDecl = module->node(generic->decl);
        AST newDecl = module->add(ASTKind::FunDecl, oldDecl.origin(), InvalidScope, InvalidType, module->clone(oldDecl.child(0)), Missing, module->clone(oldDecl.child(2)), module->clone(oldDecl.child(3)), module->clone(oldDecl.child(4)));
        Function* newFunction = module->addFunction(newDecl, generic->parent, generic->name);
        if (generic->name == InvalidSymbol)
            newFunction->anonymousIndex = generic->anonymousIndex;
        newFunction->isInstantiation = true;
        newFunction->generic = generic;
        newFunction->isCoroutine = generic->isCoroutine;
        newDecl.setChild(1, module->add(ASTKind::ResolvedFunction, newFunction));
        Scope* oldScope = oldDecl.scope();
        Scope* newScope = module->addScope(ScopeKind::Function, newDecl.node, oldDecl.scope()->parent, newFunction);

        if (!generic->instantiations)
            generic->instantiations = new map<SignatureKey, Function*>();
        generic->instantiations->put(key, newFunction);

        // The new scope is allowed to look in the caller's scope for function
        // definitions.
        newScope->instParent = methodScope;
        newFunction->methodScope = methodScope;

        newFunction->locals.append(generic->locals);
        for (auto e : oldScope->entries) {
            newScope->entries.put(e.key, e.value);
            newScope->inTable.add(e.key.symbol);
        }
        newFunction->captures.append(generic->captures);

        // Ensure our new scope is associated with our parameters/return type.
        newDecl.setScope(newScope);
        setScopes(module, newScope, newDecl.child(0));
        setScopes(module, newScope, newDecl.child(2));

        // Instantiate the signature, by clearing previously resolved types,
        // redefining generic type variables, and re-resolving the parameter
        // and return type definitions to get a fresh function type.
        Type type = instantiateSignature(newDecl, generic->isVariadic ? some<u32>(variadicParameters) : none<u32>());
        newFunction->typeIndex = type.index;
        newDecl.setType(type);

        if (!type.isFunc())
            type_error("Expected function type, but got ", type, " at ", call.locationNode());
        auto funcType = type.asFunc();
        if UNLIKELY(config::verboseInstantiation)
            println("[TYPE]\tInstantiation of ", generic, " has function type ", funcType);

        // Refine the type variables from instantiating the signature based on
        // our parameters and return type constraints.
        unify(funcType.returnType(), expectedReturnType, call.locationNode(), ctx);
        u32 typeParameterIndex = 0;
        nonTypeParameterIndex = 0;
        for (u32 i = 0; i < call.arity(); i ++) {
            if constexpr (CallProxy::hasArgumentNodes) {
                if (isTypeParameter(parent, call.argumentNode(i))) {
                    if (typeParameterIndex >= newFunction->typeParameterDecls.size())
                        type_error("Too many type parameters passed to function ", module->str(newFunction->name));
                    Type param = newFunction->module->node(newFunction->typeParameterDecls[typeParameterIndex ++]).type();
                    Type passedParam = evaluateType(module, parent, call.argumentNode(i));
                    assert(param.isVar());
                    unify(param, passedParam, call.locationNode(), ctx);
                    unify(passedParam, param, call.locationNode(), ctx);
                    continue;
                }
            }
            auto parameterType = funcType.asFunc().parameterType(nonTypeParameterIndex);
            unify(module->type(argumentTypes[nonTypeParameterIndex ++]), parameterType, call.locationNode(), ctx);
        }

        // Now we can finally explore the function body.
        computeScopes(module, newScope, newDecl.child(4));
        newDecl.setChild(4, resolveNode(newDecl.scope(), newDecl, newDecl.child(4)));

        if UNLIKELY(config::printResolvedTree)
            println(Multiline(newDecl));

        // We need to typecheck this immediately if we want the caller to learn
        // anything about this function's signature before it finishes type
        // refinement. This means we need another constraint graph.

        Constraints constraints(module, module->types, ctx.constraints->depth + 1);

        InferenceContext instantiationCtx;
        instantiationCtx.constraints = &constraints;
        instantiationCtx.lateChecks = ctx.lateChecks;
        instantiationCtx.lateResolves = ctx.lateResolves;
        instantiationCtx.instantiatedFunctions = ctx.instantiatedFunctions;
        instantiationCtx.closuresToFinalize = ctx.closuresToFinalize;
        instantiationCtx.currentInstantiation = newFunction;
        instantiationCtx.parent = &ctx;

        // TODO: It's super icky that we have so much duplication between here,
        // the global inference, and drainFunctions. I bet they can be unified.

        // Freshly evaluate constant variable declarations.
        evaluateConstants(module, newFunction);

        auto name = newDecl.child(1).variable();
        for (AST param : newDecl.child(2)) {
            if (param.kind() != ASTKind::VarDecl)
                continue;
            if (!param.child(2).missing()) {
                auto paramValue = inferChild(instantiationCtx, newFunction, param, 2);
                unify(paramValue, param.type(), newDecl, instantiationCtx);
            }
        }
        if (!funcType.isConcrete())
            instantiationCtx.ensureResolved(newDecl.type());
        if (!funcType.isFunc())
            type_error("Expected function type, but got ", funcType, " at ", call.locationNode());
        if (!newDecl.child(4).missing()) { // If we're a stub function, we don't need to do anything.
            inferChild(instantiationCtx, newDecl.function(), newDecl, 4);
            addImplicitReturns(instantiationCtx, funcType.returnType(), newDecl, newDecl.child(4), { newDecl, 4 });
        }

        if UNLIKELY(config::printTypeConstraints)
            printTypeConstraints(module->types, instantiationCtx.constraints);
        if UNLIKELY(config::printInferredTreeAfterEachPass) {
            println("| Function ", ASTWithParent { newDecl, newDecl.child(1) }, " after type discovery pass: ");
            println("*-----------------------------------");
            println(Multiline(newDecl)); println();
        }

        refineGraph(module, instantiationCtx, &ctx);
        if UNLIKELY(config::printInferredTreeAfterEachPass) {
            println("| Function ", ASTWithParent { newDecl, newDecl.child(1) }, " after type refinement pass: ");
            println("*------------------------------------");
            println(Multiline(newDecl)); println();
        }

        instantiationCtx.instantiatedFunctions->push(newFunction);
        newFunction->initialKey = move(key);

        return newFunction;
    }

    struct Overload {
        Function* function;
        TypeIndex type;
        u32 rank;
    };

    template<typename CallProxy>
    i64 computeOverloadRank(Function* overload, CallProxy call, FunctionType funcType, const_slice<TypeIndex> argumentTypes, Type returnType) {
        TypeSystem* types = returnType.types;
        i64 rank = 0;
        u32 arity = funcType.parameterCount();
        i64 value = max<u32>(arity + 1, 2); // This is what we'll use to rank overloads. It's arity + 1 so that if arity == 1, we can distinguish priority levels.
        if (!canUnify(funcType.returnType(), returnType, call.locationNode()))
            return -1;
        if (expand(funcType.returnType()) == expand(returnType) && !overload->isGeneric)
            rank += value; // Prioritize exact matches.
        else
            rank += 1;
        for (u32 i = 0; i < arity; i ++) {
            auto argType = types->get(argumentTypes[i]);
            auto parameterType = (overload->isVariadic && i == arity - 1)
                ? funcType.asFunc().parameterType(arity - 1)
                : funcType.asFunc().parameterType(i);
            auto prevRank = rank;
            if (canUnify(argType, parameterType, call.locationNode())) {
                if (expand(argType) == expand(parameterType) && !overload->isGeneric)
                    rank += value * value * value; // Prioritize exact matches.
                else if (parameterType.isConcrete() && (!expand(parameterType).isNum() || !expand(parameterType).asNum().isFloat()))
                    rank += value * value; // Prioritize ints over floats.
                else if (parameterType.isConcrete())
                    rank += value;
                else
                    rank += 1;
            } else if (i == 0 && call.knownMethodCall() && expand(argType).isPtr()) {
                argType = expand(argType).asPtr().elementType();
                if (!canUnify(argType, parameterType, call.locationNode()))
                    return -1;
                if (expand(argType) == expand(parameterType) && !overload->isGeneric)
                    rank += value * value * value; // Prioritize exact matches.
                else if (parameterType.isConcrete() && (!expand(parameterType).isNum() || !expand(parameterType).asNum().isFloat()))
                    rank += value * value; // Prioritize ints over floats.
                else if (parameterType.isConcrete())
                    rank += value;
                else
                    rank += 1;
            } else
                return -1;
        }

        if (!overload->isGeneric)
            rank *= value; // Prioritize non-generic functions.
        if (!overload->isVariadic)
            rank *= value; // Prioritize non-variadic functions.

        return rank;
    }

    struct CallResolution {
        TypeIndex type;
        Function* intrinsic;

        inline explicit CallResolution(): type(InvalidType), intrinsic(nullptr) {}
        inline explicit CallResolution(TypeIndex type_in): type(type_in), intrinsic(nullptr) {}
        inline explicit CallResolution(Function* intrinsic_in): type(Bottom), intrinsic(intrinsic_in) {}

        inline operator bool() const { return type != InvalidType; }
        inline bool isIntrinsic() { return intrinsic; }
    };

    template<typename CallProxy>
    CallResolution refineOverloadedCall(InferenceContext& ctx, Function* function, CallProxy call) {
        Overloads* overloads = call.overloads();
        auto returnType = call.returnType(ctx);
        TypeSystem* types = returnType.types;

        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tRefining overloaded call ", call.locationNode());

        vec<Overload> possibleFunctions;
        vec<TypeIndex, 8> argumentTypes;
        bool hasTypeParameters = false;
        argumentTypes.reserveTo(call.arity());
        for (u32 i = 0; i < call.arity(); i ++) {
            if constexpr(CallProxy::hasArgumentNodes) if (isTypeParameter(function, call.argumentNode(i))) {
                hasTypeParameters = true;
                continue;
            }
            argumentTypes.pushUnchecked(call.argumentType(ctx, i).index);
        }

        Module* module = call.module();
        overloads->forEachFunction([&](Function* overload) {
            if (overload->isConst) {
                // TODO: Possibly re-evaluate this. It kind of sucks that
                // const functions can't be reused on runtime values, since
                // probably a lot of them will encode fairly simple
                // computational tasks. On the other hand, drawing a line
                // between compile-time and runtime semantics is I think a
                // value-add overall. Maybe at some point in the future though,
                // we can do something like monomorphizing const functions onto
                // runtime values as if they were declared generic from the
                // start.
                return;
            }
            for (const auto& candidate : possibleFunctions) {
                if (candidate.function == overload)
                    return;
            }

            auto type = expand(overload->type());
            type_assert(type.isFunc());
            auto funcType = type.asFunc();
            if (!overload->isVariadic && argumentTypes.size() != funcType.asFunc().parameterCount())
                return;
            if (hasTypeParameters && !overload->isGeneric)
                return;

            if UNLIKELY(config::verboseUnify >= 3)
                println("[TYPE]\tConsidering overload ", overload->compilation->str(overload->name), "/", overload->index, " with type ", funcType);

            i64 rank = computeOverloadRank(overload, call, funcType, argumentTypes, returnType);
            if (rank < 0)
                return;

            if UNLIKELY(config::verboseUnify >= 3)
                println("[TYPE]\t - Added matching overload ", type, " with rank ", rank);

            possibleFunctions.push({ overload, type.index, (u32)rank });
        });

        u32 maxRank = 0;
        for (const auto& func : possibleFunctions)
            maxRank = max(func.rank, maxRank);
        possibleFunctions.removeIf([=](const Overload& overload) -> bool { return overload.rank != maxRank; });

        if (possibleFunctions.size() > 1) {
            // This is getting messy...let's see if we can use some heuristic
            // to disambiguate the call. We conjure up a concrete type for each
            // parameter, and see if this changes our rank calculation.

            Type newReturnType = returnType;
            if (newReturnType.isVar()) {
                Type newAssignment = expand(canonicalTypeInBounds(types, returnType.asVar().lowerBound(), returnType.asVar().upperBound()));
                if (newAssignment != Bottom)
                    newReturnType = newAssignment;
            }

            vec<TypeIndex, 8> newArgumentTypes;
            newArgumentTypes.reserveTo(argumentTypes.size());
            for (TypeIndex ti : argumentTypes) {
                Type type = types->get(ti);
                if (type.isVar()) {
                    Type newAssignment = expand(canonicalTypeInBounds(types, type.asVar().lowerBound(), type.asVar().upperBound()));
                    if (newAssignment != Bottom)
                        type = newAssignment;
                }
                newArgumentTypes.pushUnchecked(type.index);
            }

            i64 newMaxRank = -1;

            if UNLIKELY(config::verboseUnify >= 3) {
                print("[TYPE]\tTrying second layer overload refinement with resolved function type ");
                print(newReturnType, '(');
                for (u32 i = 0; i < newArgumentTypes.size(); i ++) {
                    if (i > 0)
                        print(", ");
                    print(types->get(newArgumentTypes[i]));
                }
                println(')');
                print("[TYPE]\tCandidates are ");
                for (const auto& func : possibleFunctions)
                    print(types->get(func.type), ", ");
                println();
            }

            for (auto& func : possibleFunctions) {
                auto funcType = types->get(func.type).asFunc();
                i64 rank = computeOverloadRank(func.function, call, funcType, newArgumentTypes, newReturnType);
                if UNLIKELY(config::verboseUnify >= 3)
                    println("[TYPE]\tRank of candidate with type ", funcType, " is ", rank);
                if (rank > newMaxRank)
                    newMaxRank = rank;
                func.rank = rank;
            }
            possibleFunctions.removeIf([=](const Overload& overload) -> bool { return overload.rank != newMaxRank; });

            if (possibleFunctions.size() == 0 || possibleFunctions.size() > 1)
                type_error("Overloaded call ", call.locationNode(), " is ambiguous.");
        }

        if (possibleFunctions.size() == 1) {
            Function* candidate = possibleFunctions[0].function;
            if (candidate->intrinsic)
                return CallResolution(candidate);
            if (candidate->isGeneric) {
                InferenceContext* iter = &ctx;
                while (true) {
                    if (iter->currentInstantiation && iter->currentInstantiation->generic == candidate)
                        candidate = iter->currentInstantiation;
                    if (!iter->parent)
                        break;
                    iter = iter->parent;
                }
                if (candidate->isGeneric)
                    candidate = instantiate(ctx, function, candidate, call);
                possibleFunctions[0].type = candidate->typeIndex;
            }
            call.resolveCallee(module->add(ASTKind::ResolvedFunction, candidate));
            return CallResolution(possibleFunctions[0].type);
        }
        return CallResolution();
    }

    template<typename CallProxy>
    CallResolution refineCall(InferenceContext& ctx, Function* function, CallProxy call) {
        Module* module = call.module();
        auto type = call.calleeType(ctx);
        if (type.isVar()) {
            Type assignment = canonicalTypeInBounds(type.types, type.asVar().lowerBound(), type.asVar().upperBound());
            if (assignment.isFunc())
                type = assignment; // We don't make this a final binding, since functions are invariant anyway, and it's possible we may widen afterwards.
        }
        if (!type.isFunc())
            type_error("Expected function type, but got ", type, " at ", call.locationNode());
        auto funcType = type.asFunc();
        bool isVariadic = call.calleeNode().kind() == ASTKind::ResolvedFunction ? call.calleeNode().resolvedFunction()->isVariadic : false;
        type_assert(call.arity() >= funcType.asFunc().parameterCount() - (isVariadic ? 1 : 0));

        auto returnType = call.returnType(ctx);
        if (!canUnify(funcType.returnType(), returnType, call.locationNode()))
            return CallResolution();
        u32 remainingTypeParameters = call.calleeNode().kind() == ASTKind::ResolvedFunction ? call.callee()->typeParameterDecls.size() : 0;
        u32 nonTypeParameters = 0;
        for (u32 i = 0; i < call.arity(); i ++) {
            if constexpr (CallProxy::hasArgumentNodes) if (isTypeParameter(function, call.argumentNode(i)))
                continue;
            auto arg = call.argumentType(ctx, i);
            Type parameterType;
            if (isVariadic && nonTypeParameters >= funcType.asFunc().parameterCount() - 1) {
                parameterType = funcType.asFunc().parameterType(funcType.asFunc().parameterCount() - 1);
                nonTypeParameters ++;
            } else {
                type_assert(nonTypeParameters < funcType.asFunc().parameterCount());
                parameterType = funcType.asFunc().parameterType(nonTypeParameters ++);
            }
            if (!canUnify(arg, parameterType, call.locationNode()))
                return CallResolution();
        }

        // We already rejected if any unification failed, now we need to make
        // those unifications permanent to inform the future resolution.
        if (expand(funcType.returnType()).isConcrete())
            unify(expand(funcType.returnType()), returnType, call.locationNode(), ctx);
        nonTypeParameters = 0;
        for (u32 i = 0; i < call.arity(); i ++) {
            if constexpr (CallProxy::hasArgumentNodes) if (isTypeParameter(function, call.argumentNode(i)))
                continue;
            auto arg = call.argumentType(ctx, i);
            Type parameterType;
            if (isVariadic && nonTypeParameters >= funcType.asFunc().parameterCount() - 1) {
                parameterType = funcType.asFunc().parameterType(funcType.asFunc().parameterCount() - 1);
                nonTypeParameters ++;
            } else
                parameterType = funcType.asFunc().parameterType(nonTypeParameters ++);
            if (expand(parameterType).isConcrete())
                unify(arg, parameterType, call.locationNode(), ctx);
        }

        if (call.calleeNode().kind() == ASTKind::ResolvedFunction) {
            Function* callee = call.callee();
            type_assert(!callee->isConst); // Should have already dealt with such calls.
            if (callee->intrinsic)
                return CallResolution(callee);
            if (callee->isGeneric) {
                InferenceContext* iter = &ctx;
                while (true) {
                    if (iter->currentInstantiation && iter->currentInstantiation->generic == callee)
                        callee = iter->currentInstantiation;
                    if (!iter->parent)
                        break;
                    iter = iter->parent;
                }
                if (callee->isGeneric)
                    callee = instantiate(ctx, function, callee, call);
                call.resolveCallee(module->add(ASTKind::ResolvedFunction, callee));
                return CallResolution(callee->typeIndex);
            }
        }

        return CallResolution((TypeIndex)funcType.index);
    }

    struct LoopBindingRefinementResult {
        RefinementResult canRefine;
        maybe<u64> expandCount;
        bool mustExpand;
    };

    bool isConst(AST ast) {
        switch (ast.kind()) {
            case ASTKind::Int:
            case ASTKind::Unsigned:
            case ASTKind::Float:
            case ASTKind::Char:
            case ASTKind::Bool:
            case ASTKind::String:
                return true;
            case ASTKind::Paren:
                // We can wind up wrapping constants in parentheses sometimes
                // when we don't have the luxury of replacing a branch node
                // with a leaf. So we look one layer deep.
                return isConst(ast.child(0));
            default:
                return false;
        }
    }

    Value evaluateConst(AST ast) {
        switch (ast.kind()) {
            case ASTKind::Int:
                return boxInt(ast.intConst());
            case ASTKind::Unsigned:
                return boxUnsigned(ast.uintConst());
            case ASTKind::Float:
                return boxFloat(ast.floatConst());
            case ASTKind::Char:
                return boxChar(ast.charConst());
            case ASTKind::Bool:
                return boxBool(ast.boolConst());
            case ASTKind::String:
                return makeString(ast.module->str(ast.stringConst()));
            case ASTKind::Paren:
                return evaluateConst(ast.child(0));
            default:
                unreachable("Tried to evaluate non-constant node ", ast);
        }
    }

    LoopBindingRefinementResult refineLoopBinding(InferenceContext& ctx, Function* function, AST ast, u32 child) {
        Module* module = ast.module;
        AST binding = ast.child(child);
        switch (binding.kind()) {
            case ASTKind::IteratorBinding: {
                Type baseType = expand(inferredType(ctx, function, binding.child(1)));

                if (baseType.isVar()) {
                    Type assignment = canonicalTypeInBounds(module->types, baseType.asVar().lowerBound(), baseType.asVar().upperBound());
                    if (assignment == Bottom)
                        return { NotEnoughInformation, none<u64>(), false };
                    baseType.asVar().makeEqual(assignment);
                    baseType = assignment;
                }

                binding.setType(baseType);

                if (baseType.isTuple())
                    return { RefineSuccess, some<u64>(baseType.asTuple().count()), true };
                if (baseType.isArray() && !baseType.asArray().isTop() && !baseType.asArray().isBottom())
                    return { RefineSuccess, some<u64>(baseType.asArray().length()), false };

                if (baseType.isPtr()) {
                    auto element = expand(baseType.asPtr().elementType());
                    if (element.isVar()) {
                        Type assignment = canonicalTypeInBounds(module->types, lowerBound(element), upperBound(element));
                        if (assignment == Bottom)
                            return { NotEnoughInformation, none<u64>(), false };
                        element.asVar().makeEqual(assignment);
                        element = assignment;
                    }
                    if (element.isTuple())
                        return { RefineSuccess, some<u64>(element.asTuple().count()), true };
                    if (element.isArray() && !element.asArray().isTop() && !element.asArray().isBottom())
                        return { RefineSuccess, some<u64>(element.asArray().length()), false };
                }
                return { RefineSuccess, none<u64>(), false };
            }

            case ASTKind::RangeIncrBinding:
            case ASTKind::RangeDecrBinding:
                if (isConst(binding.child(0)) && isConst(binding.child(2))) {
                    auto lhs = evaluateConst(binding.child(0)), rhs = evaluateConst(binding.child(2));
                    bool incr = binding.kind() == ASTKind::RangeIncrBinding;
                    if (lhs.kind() == Value::Float || rhs.kind() == Value::Float) {
                        auto lf = toFloat(lhs), rf = toFloat(rhs);
                        lf += binding.child(3).boolConst() ? 0 : (incr ? 1 : -1);
                        rf += binding.child(4).boolConst() ? (incr ? 1 : -1) : 0;
                        if (incr != (lf < rf) || is_nan(lf) || is_nan(rf))
                            return { RefineSuccess, some<u64>(0), false };
                        return { RefineSuccess, some<u64>(u64(floor(incr ? rf - lf : lf - rf))) };
                    } else if (lhs.kind() == Value::Unsigned && rhs.kind() == Value::Unsigned) {
                        lhs.u += binding.child(3).boolConst() ? 0 : (incr ? 1 : -1);
                        rhs.u += binding.child(4).boolConst() ? (incr ? 1 : -1) : 0;
                        if (incr != (lhs.u < rhs.u))
                            return { RefineSuccess, some<u64>(0), false };
                        return { RefineSuccess, some<u64>(incr ? rhs.u - lhs.u : lhs.u - rhs.u), false };
                    } else if (lhs.isAnyInt() && rhs.isAnyInt()) {
                        if ((rhs.i < 0 && rhs.kind() == Value::Unsigned)
                            || (lhs.i < 0 && lhs.kind() == Value::Unsigned))
                            type_error("Bounds of ranged loop binding group overflow.");
                        lhs.i += binding.child(3).boolConst() ? 0 : (incr ? 1 : -1);
                        rhs.i += binding.child(4).boolConst() ? (incr ? 1 : -1) : 0;
                        if (incr != (lhs.i < rhs.i))
                            return { RefineSuccess, some<u64>(0), false };
                        return { RefineSuccess, some<u64>(incr ? rhs.u - lhs.u : lhs.u - rhs.u), false };
                    } else
                        type_error("Invalid bounds of ranged for loop binding ", ASTWithParent(binding, binding.child(0)), " and ", ASTWithParent(binding, binding.child(1)));
                }
                return { RefineSuccess, none<u64>(), false };
            default:
                unreachable("Invalid binding in loop: ", ASTWithParent { ast, ast.child(child) });
        }
    }

    struct SplatRefinementResult {
        RefinementResult didRefine;
        AST newNode;
    };

    RefinementResult expandSplat(InferenceContext& ctx, Function* function, AST splat, vec<IndexedAST>& bindings, vec<IndexedAST>& nodes) {
        Module* module = splat.module;
        auto base = splat.indexedChild(0);
        Type srcType = expand(inferredType(ctx, function, base));
        Type baseType = dereferenceIfPointer(module, srcType, false);
        bool didDereference = baseType.index != srcType.index;

        while (baseType.isVar()) {
            Type assignment = canonicalTypeInBounds(module->types, baseType.asVar().lowerBound(), baseType.asVar().upperBound());
            if (assignment.isPtr() && !didDereference) {
                baseType = assignment = assignment.asPtr().elementType();
                didDereference = true;
                continue;
            }
            if (assignment == Bottom)
                return NotEnoughInformation;
            break;
        }

        if (baseType.isVar())
            baseType = concreteType(module, baseType);

        if (baseType.isTuple()) {
            auto var = module->addTempNode(function, baseType);
            bindings.push(module->add(ASTKind::VarDecl, splat.origin(), splat.scope(), baseType, Missing, var, base).reconstituteOrigin());
            auto tupleType = baseType.asTuple();
            for (u32 i = 0; i < tupleType.count(); i ++)
                nodes.push(module->add(ASTKind::GetField, splat.origin(), splat.scope(), tupleType.fieldType(i), var, FieldId(i)).reconstituteOrigin());
            return RefineSuccess;
        } else if (baseType.isArray()) {
            auto var = module->addTempNode(function, baseType);
            bindings.push(module->add(ASTKind::VarDecl, splat.origin(), splat.scope(), baseType, Missing, var, base).reconstituteOrigin());
            auto arrayType = baseType.asArray();
            type_assert(!arrayType.isBottom() && !arrayType.isTop());
            for (u32 i = 0; i < arrayType.length(); i ++)
                nodes.push(module->add(ASTKind::GetIndex, splat.origin(), splat.scope(), arrayType.elementType(), var,
                    module->add(ASTKind::Unsigned, Constant::UnsignedConst(i)).withOrigin(splat.origin())).reconstituteOrigin());
            return RefineSuccess;
        }
        unreachable("TODO: Non-compile-time-known splats.");
    }

    SplatRefinementResult expandSplats(InferenceContext& ctx, Function* function, AST ast) {
        vec<IndexedAST> bindings, newChildren;
        for (u32 i = 0; i < ast.arity(); i ++) {
            if (ast.child(i).kind() == ASTKind::Splat) {
                if (expandSplat(ctx, function, ast.child(i), bindings, newChildren) == NotEnoughInformation)
                    return { NotEnoughInformation, AST() };
                continue;
            }
            newChildren.push(ast.indexedChild(i));
        }
        IndexedAST expanded = ast.module->add(ast.kind(), ast.origin(), ast.scope(), ast.type(), newChildren).reconstituteOrigin();
        if (bindings.size())
            expanded = ast.module->add(ASTKind::Do, ast.origin(), ast.scope(), ast.type(), bindings, expanded).reconstituteOrigin();
        if UNLIKELY(config::verboseUnify >= 2)
            println("[TYPE]\tExpanded splats from ", ast, " to ", expanded);
        ast = ast.module->replace(ast, expanded);
        while (ast.kind() == ASTKind::Do)
            ast = ast.child(ast.arity() - 1);
        return { RefineSuccess, ast };
    }

    RefinementResult refine(InferenceContext& ctx, Function* function, AST ast, Type refinedType) {
        Module* module = ast.module;

        if UNLIKELY(config::verboseUnify >= 3)
            println("[TYPE]\tRefining node ", ast, " (", ast.node, ") for refined type ", refinedType);

        switch (ast.kind()) {
            case ASTKind::GetField:
            case ASTKind::AddrField:
            case ASTKind::EnsureAddrField:
            case ASTKind::SetField: {
                Type srcType = expand(inferredType(ctx, function, ast.child(0)));
                Type baseType = dereferenceIfPointer(module, srcType, ast.kind() == ASTKind::SetField);
                bool didDereference = baseType.index != srcType.index;

                while (baseType.isVar()) {
                    Type assignment = canonicalTypeInBounds(module->types, baseType.asVar().lowerBound(), baseType.asVar().upperBound());
                    if (assignment.isPtr() && !didDereference) {
                        baseType = assignment = assignment.asPtr().elementType();
                        didDereference = true;
                        continue;
                    }
                    if (assignment == Bottom)
                        return NotEnoughInformation;
                    break;
                }

                if (baseType.isVar())
                    baseType = concreteType(module, baseType);

                Type fieldType;
                if (baseType.isStruct()) {
                    assert(isIdentifier(ast.child(1)));
                    Symbol field = ast.child(1).symbol();

                    auto structType = baseType.asStruct();
                    vec<pair<rune, u32>> swizzleCandidates;
                    for (u32 i = 0; i < structType.count(); i ++) {
                        if (field == structType.fieldName(i)) {
                            ast.setChild(1, module->add(ASTKind::Field, FieldId(i)));
                            fieldType = structType.fieldType(i);
                            break;
                        }
                        auto name = module->str(structType.fieldName(i));
                        if (name.size() == 1 || (name.size() < 4 && utf8_length(name.data(), name.size()) == 1)) {
                            swizzleCandidates.push({ 0, i });
                            if (name.size() == 1)
                                swizzleCandidates.back().first = name[0];
                            else
                                utf8_decode(name.data(), name.size(), &swizzleCandidates.back().first, 1);
                        }
                    }

                    // Try swizzling if there were single-letter fields.
                    if (!fieldType && swizzleCandidates.size()) {
                        auto name = ast.module->str(field);
                        vec<FieldId> indices;
                        bool swizzleFailed = false;
                        const i8* ptr = name.data();
                        while (ptr != name.end()) {
                            rune r;
                            ptr = utf8_decode_forward(ptr, &r);
                            u32 sizeBefore = indices.size();
                            for (auto p : swizzleCandidates) if (p.first == r) {
                                indices.push(FieldId(p.second));
                                break;
                            }
                            if (indices.size() == sizeBefore) {
                                // No match found, swizzle failed.
                                swizzleFailed = true;
                                break;
                            }
                        }
                        type_assert(!swizzleFailed); // If swizzling failed, this is just a bad access.

                        vec<Type> fieldTypes;
                        for (FieldId i : indices)
                            fieldTypes.push(ast.kind() == ASTKind::AddrField ? module->ptrType(structType.fieldType(i.id)) : structType.fieldType(i.id));
                        Type result = module->tupleType(fieldTypes);
                        unify(result, refinedType, ast, ctx);
                        switch (ast.kind()) {
                            case ASTKind::GetField:
                                module->replace(ast, module->add(ASTKind::GetFields, ast.origin(), ast.scope(), result, ast.indexedChild(0), indices));
                                break;
                            case ASTKind::AddrField:
                                module->replace(ast, module->add(ASTKind::AddrFields, ast.origin(), ast.scope(), result, ast.indexedChild(0), indices));
                                break;
                            case ASTKind::EnsureAddrField:
                                unreachable("TODO: Implement swizzling for ensured field.");
                                break;
                            case ASTKind::SetField:
                                ast = module->replace(ast, module->add(ASTKind::SetFields, ast.origin(), ast.scope(), module->voidType(), ast.indexedChild(0), indices, ast.indexedChild(2)));
                                unify(inferredType(ctx, function, ast.child(ast.arity() - 1)), refinedType, ast, ctx);
                                unify(refinedType, result, ast, ctx);
                                break;
                            default:
                                unreachable("Expected a field access.");
                        }
                        return RefineSuccess;
                    }

                    if (!fieldType)
                        type_error("Undefined field name '", module->str(field), "'");
                } else if (baseType.isTuple()) {
                    assert(ast.child(1).kind() == ASTKind::Unsigned);
                    auto id = ast.child(1).uintConst();
                    auto tupleType = baseType.asTuple();
                    if (id >= tupleType.count())
                        type_error("Tried to access field ", id, " of tuple with only ", tupleType.count(), " members.");
                    ast.setChild(1, module->add(ASTKind::Field, FieldId(id)));
                    fieldType = tupleType.fieldType(id);
                } else
                    type_error("Couldn't access field from base of type ", baseType);

                fieldType = expand(fieldType);
                switch (ast.kind()) {
                    case ASTKind::GetField:
                        unify(fieldType, refinedType, ast, ctx);
                        return RefineSuccess;
                    case ASTKind::AddrField:
                        unifySubstituting(fieldType, refinedType, ast, ctx);
                        return RefineSuccess;
                    case ASTKind::SetField:
                        unify(inferredType(ctx, function, ast.child(2)), fieldType, ast, ctx);
                        refinedType.asVar().makeEqual(module->voidType());
                        return RefineSuccess;
                    case ASTKind::EnsureAddrField: {
                        refinedType = ast.type();
                        if (fieldType.isPtr()) {
                            unifySubstituting(fieldType, refinedType, ast, ctx);
                            ast.setKind(ASTKind::GetField);
                        } else {
                            assert(refinedType.isPtr());
                            unifySubstituting(fieldType, refinedType.asPtr().elementType(), ast, ctx);
                            ast.setKind(ASTKind::AddrField);
                        }
                        return RefineSuccess;
                    }
                    default:
                        unreachable("Expected a field access.");
                }
            }

            case ASTKind::GetFields:
            case ASTKind::AddrFields:
            case ASTKind::SetFields: {
                Type baseType = inferredType(ctx, function, ast.child(0));
                bool didDereference = false;

                if (baseType.isVar())
                    baseType = concreteType(module, baseType);

                if (baseType.isPtr()) {
                    // Implicit dereference is permitted on field access.
                    baseType = expand(baseType.asPtr().elementType());
                    didDereference = true;
                }

                while (baseType.isVar()) {
                    Type assignment = canonicalTypeInBounds(module->types, baseType.asVar().lowerBound(), baseType.asVar().upperBound());
                    if (assignment.isPtr() && !didDereference) {
                        baseType = assignment = assignment.asPtr().elementType();
                        didDereference = true;
                        continue;
                    }
                    if (assignment == Bottom)
                        return NotEnoughInformation;
                    break;
                }

                if (baseType.isVar())
                    baseType = concreteType(module, baseType);

                vec<TypeIndex> fieldTypes;
                if (baseType.isStruct()) {
                    auto structType = baseType.asStruct();
                    for (u32 i = 1; i < ast.arity() - (ast.kind() == ASTKind::SetFields ? 1 : 0); i ++) {
                        Symbol field = ast.child(i).symbol();
                        bool foundField = false;
                        for (u32 j = 0; j < structType.count(); j ++) {
                            if (field == structType.fieldName(j)) {
                                ast.setChild(i, module->add(ASTKind::Field, FieldId(j)));
                                fieldTypes.push(structType.fieldTypeIndex(j));
                                foundField = true;
                                break;
                            }
                        }
                        type_assert(foundField);
                    }
                } else if (baseType.isTuple()) {
                    auto tupleType = baseType.asTuple();
                    for (u32 i = 1; i < ast.arity() - (ast.kind() == ASTKind::SetFields ? 1 : 0); i ++) {
                        auto id = ast.child(i).uintConst();
                        if (id >= tupleType.count())
                            type_error("Tried to access field ", id, " of tuple with only ", tupleType.count(), " members.");
                        ast.setChild(i, module->add(ASTKind::Field, FieldId(id)));
                        fieldTypes.push(tupleType.fieldTypeIndex(id));
                    }
                } else
                    unreachable("Unexpected base type '", baseType, "' in multi-field access.");

                switch (ast.kind()) {
                    case ASTKind::GetFields: {
                        for (auto& index : fieldTypes)
                            index = expand(module->types, index);
                        unify(module->tupleType(fieldTypes), refinedType, ast, ctx);
                        return RefineSuccess;
                    }
                    case ASTKind::AddrFields:
                        for (auto& index : fieldTypes)
                            index = module->ptrType(expand(module->types, index)).index;
                        unifySubstituting(module->tupleType(fieldTypes), refinedType, ast, ctx);
                        return RefineSuccess;
                    case ASTKind::SetFields: {
                        for (auto& index : fieldTypes)
                            index = expand(module->types, index);
                        unify(refinedType, module->tupleType(fieldTypes), ast, ctx);
                        unify(inferredType(ctx, function, ast.child(ast.arity() - 1)), refinedType, ast, ctx);
                        return RefineSuccess;
                    }
                    default:
                        unreachable("Expected a field access.");
                }
            }

            case ASTKind::ForExpr:
            case ASTKind::SplatForExpr:
                unreachable("TODO: For expressions.");

            case ASTKind::For: {
                bool mustExpand = false;
                maybe<u64> expandCount = none<u64>();
                for (u32 i = 0; i < ast.arity() - 1; i ++) {
                    auto result = refineLoopBinding(ctx, function, ast, i);
                    if (result.canRefine == NotEnoughInformation)
                        return NotEnoughInformation;
                    if (i == 0 || !result.expandCount)
                        expandCount = result.expandCount;
                    else if (!expandCount)
                        continue;
                    else if (*expandCount != *result.expandCount)
                        *expandCount = min(*expandCount, *result.expandCount);
                    if (result.mustExpand)
                        mustExpand = true;
                }

                if (mustExpand && !expandCount)
                    type_error("Binding group requires expansion at compile time, but the number of loop iterations is not known at compile time.");

                if (mustExpand) {
                    vec<IndexedAST> expansion, setups, vars;
                    for (u32 i = 0; i < ast.arity() - 1; i ++) switch (ast.child(i).kind()) {
                        case ASTKind::IteratorBinding:
                            vars.push(module->addTempNode(function, ast.child(i).typeIndex()).withOrigin(ast.child(0).childOrigin(1)));
                            setups.push(module->add(ASTKind::VarDecl, ast.child(i).childOrigin(1), ast.scope(), vars.back().typeIndex(function), module->add(ASTKind::Missing).positionless(), vars.back(), ast.child(i).child(1)).reconstituteOrigin());
                            break;
                        default:
                            vars.push(module->add(ASTKind::Missing).positionless());
                            break;
                    }
                    for (u64 i = 0; i < *expandCount; i ++) {
                        vec<IndexedAST> checks;
                        for (u32 j = 0; j < ast.arity() - 1; j ++) switch (ast.child(j).kind()) {
                            case ASTKind::IteratorBinding: {
                                IndexedAST value;
                                if (ast.child(j).type().isTuple())
                                    value = module->add(ASTKind::GetField, ast.childOrigin(j), InvalidScope, InvalidType, vars[j], module->add(ASTKind::Unsigned, Constant::UnsignedConst(i)).positionless()).reconstituteOrigin();
                                else if (ast.child(j).type().isArray())
                                    value = module->add(ASTKind::GetIndex, ast.childOrigin(j), InvalidScope, InvalidType, vars[j], module->add(ASTKind::Unsigned, Constant::UnsignedConst(i)).positionless()).reconstituteOrigin();
                                checks.push(module->add(ASTKind::Is, ast.childOrigin(j), InvalidScope, InvalidType, value, module->clone(ast.child(j).indexedChild(0))).reconstituteOrigin());
                                break;
                            }
                            case ASTKind::RangeIncrBinding:
                            case ASTKind::RangeDecrBinding: {
                                Value first = evaluateConst(ast.child(j).child(0));
                                bool incr = ast.child(j).kind() == ASTKind::RangeIncrBinding;
                                bool inclusive = ast.child(j).child(3).boolConst();
                                IndexedAST value;
                                if (first.kind() == Value::Float)
                                    value = module->add(ASTKind::Float, Constant::FloatConst(first.f + (incr ? i : -i) + (inclusive ? 0 : (incr ? 1 : -1)))).positionless();
                                else if (first.kind() == Value::Unsigned)
                                    value = module->add(ASTKind::Unsigned, Constant::UnsignedConst(first.u + (incr ? i : -i) + (inclusive ? 0 : (incr ? 1 : -1)))).positionless();
                                else if (first.kind() == Value::Int)
                                    value = module->add(ASTKind::Int, Constant::IntConst(first.i + (incr ? i : -i) + (inclusive ? 0 : (incr ? 1 : -1)))).positionless();
                                checks.push(module->add(ASTKind::Is, ast.childOrigin(j), InvalidScope, InvalidType, value, module->clone(ast.child(j).indexedChild(1))).reconstituteOrigin());
                                break;
                            }

                            default:
                                unreachable("Not a valid binding: ", ast.child(j));
                        }

                        IndexedAST term = module->clone(ast.child(ast.arity() - 1)).reconstituteOrigin(ast.childOrigin(ast.arity() - 1)); // Clone the body.
                        for (i64 j = i64(ast.arity()) - 2; j >= 0; j --) {
                            u32 breakIf = ast.child(j).kind() == ASTKind::IteratorBinding ? 2 : 5;
                            u32 continueUnless = ast.child(j).kind() == ASTKind::IteratorBinding ? 3 : 6;
                            if (!ast.child(j).child(continueUnless).missing()) // continue unless
                                term = module->add(ASTKind::If, ast.child(j).childOrigin(continueUnless), InvalidScope, InvalidType, module->clone(ast.child(j).indexedChild(continueUnless)), term).reconstituteOrigin();
                            if (!ast.child(j).child(breakIf).missing()) // break if
                                term = module->add(ASTKind::Do, ast.child(j).childOrigin(breakIf), InvalidScope, InvalidType,
                                    module->add(ASTKind::If, ast.child(j).childOrigin(breakIf), InvalidScope, InvalidType,
                                        module->clone(ast.child(j).indexedChild(breakIf)),
                                        module->add(ASTKind::Break, ast.child(j).childOrigin(breakIf), InvalidScope, InvalidType).reconstituteOrigin()).reconstituteOrigin(),
                                    term).reconstituteOrigin();
                            term = module->add(ASTKind::If, checks[j].origin(), InvalidScope, InvalidType, checks[j], term).reconstituteOrigin();
                        }
                        expansion.push(term);
                    }
                    expansion.push(module->add(ASTKind::Break, ast.origin(), InvalidScope, InvalidType).reconstituteOrigin());
                    IndexedAST loop = module->add(ASTKind::While, ast.origin(), InvalidScope, InvalidType, module->add(ASTKind::Bool, Constant::BoolConst(true)).positionless(),
                        module->add(ASTKind::Do, ast.origin(), InvalidScope, InvalidType, expansion).reconstituteOrigin()).reconstituteOrigin();
                    computeScopes(module, ast.scope(), loop);
                    resolveNode(ast.scope(), ast, loop);

                    IndexedAST newNode = module->replace(ast, module->add(ASTKind::Do, ast.origin(), ast.scope(), module->voidType(), setups, loop)).reconstituteOrigin();
                    inferChild(ctx, function, newNode, newNode.arity() - 1);
                } else {
                    vec<IndexedAST> iterables, setups;
                    for (u32 i = 0; i < ast.arity() - 1; i ++) switch (ast.child(i).kind()) {
                        case ASTKind::IteratorBinding: {
                            iterables.push(module->addTempNode(function, ast.child(i).typeIndex()).withOrigin(ast.child(0).childOrigin(1)));
                            setups.push(module->add(ASTKind::VarDecl, ast.child(i).childOrigin(1), ast.scope(), iterables.back().typeIndex(function), Missing, iterables.back(), ast.child(i).indexedChild(1)).reconstituteOrigin());
                            break;
                        }
                        case ASTKind::RangeIncrBinding:
                        case ASTKind::RangeDecrBinding: {
                            auto lt = inferredType(ctx, function, ast.child(i).child(0)), rt = inferredType(ctx, function, ast.child(i).child(2));
                            iterables.push(module->addTempNode(function).withOrigin(ast.child(i).childOrigin(0)));
                            iterables.push(module->addTempNode(function).withOrigin(ast.child(i).childOrigin(2)));
                            auto lv = module->add(ASTKind::VarDecl, ast.child(i).childOrigin(0), ast.scope(), InvalidType, Missing, iterables[iterables.size() - 2], ast.child(i).indexedChild(0)).reconstituteOrigin();
                            auto rv = module->add(ASTKind::VarDecl, ast.child(i).childOrigin(2), ast.scope(), InvalidType, Missing, iterables[iterables.size() - 1], ast.child(i).indexedChild(2)).reconstituteOrigin();
                            lv.setType(module->varType((AST)lv));
                            rv.setType(module->varType((AST)rv));
                            ctx.ensureResolved(lv.type());
                            ctx.ensureResolved(rv.type());
                            if (function && function->isCoroutine) {
                                auto& lc = function->captures[lv.child(1).variable()];
                                auto& rc = function->captures[rv.child(1).variable()];
                                lc.type = function->locals[lc.index].type = lv.typeIndex();
                                rc.type = function->locals[rc.index].type = rv.typeIndex();
                            } else if (function) {
                                function->locals[lv.child(1).variable()].type = lv.typeIndex();
                                function->locals[rv.child(1).variable()].type = rv.typeIndex();
                            } else {
                                module->globals[lv.child(1).variable()].type = lv.typeIndex();
                                module->globals[rv.child(1).variable()].type = rv.typeIndex();
                            }
                            unify(lt, lv, ctx);
                            unify(rt, rv, ctx);
                            setups.push(lv, rv);
                            break;
                        }
                        default:
                            unreachable("Not a valid binding: ", ast.child(i));
                    }
                    vec<IndexedAST> vars, inits;
                    u32 iterableCount = 0;
                    for (u32 i = 0; i < ast.arity() - 1; i ++) switch (ast.child(i).kind()) {
                        case ASTKind::IteratorBinding:
                            vars.push(module->addTempNode(function));
                            inits.push(module->add(ASTKind::VarDecl, ast.child(i).childOrigin(0), InvalidScope, InvalidType,
                                Missing, vars.back(),
                                module->add(ASTKind::CallMethod, ast.child(i).childOrigin(1), InvalidScope, InvalidType, Identifier(MethodIter), iterables[iterableCount ++])).reconstituteOrigin());
                            break;
                        case ASTKind::RangeIncrBinding:
                        case ASTKind::RangeDecrBinding: {
                            vars.push(module->addTempNode(function));
                            IndexedAST start = iterables[iterableCount ++];
                            iterableCount ++; // Skip end for now.
                            if (!ast.child(i).child(3).boolConst()) // Not inclusive
                                start = module->add(
                                    ast.kind() == ASTKind::RangeIncrBinding ? ASTKind::Add : ASTKind::Sub,
                                    ast.child(i).childOrigin(0), InvalidScope, InvalidType,
                                    start,
                                    module->add(ASTKind::Unsigned, Constant::UnsignedConst(1)).positionless()
                                ).reconstituteOrigin();
                            inits.push(module->add(ASTKind::VarDecl, ast.child(i).childOrigin(0), InvalidScope, InvalidType, Missing, vars.back(), start).reconstituteOrigin());
                            break;
                        }
                        default:
                            unreachable("Not a valid binding: ", ast.child(i));
                    }
                    IndexedAST init = inits.size() != 1 ? module->add(ASTKind::Do, ast.origin(), InvalidScope, InvalidType, inits).reconstituteOrigin() : inits[0];

                    IndexedAST condition;
                    iterableCount = 0;
                    for (u32 i = 0; i < ast.arity() - 1; i ++) {
                        IndexedAST cond;
                        switch (ast.child(i).kind()) {
                            case ASTKind::IteratorBinding: {
                                cond = module->add(ASTKind::Not, ast.childOrigin(i), InvalidScope, InvalidType,
                                    module->add(ASTKind::CallMethod, ast.childOrigin(i), InvalidScope, InvalidType, Identifier(MethodDone), vars[i]).reconstituteOrigin()).reconstituteOrigin();
                                iterableCount ++;
                                break;
                            }
                            case ASTKind::RangeIncrBinding: {
                                iterableCount ++;
                                cond = module->add(ast.child(i).child(4).boolConst() ? ASTKind::LessEq : ASTKind::Less, ast.childOrigin(i), InvalidScope, InvalidType,
                                    vars[i], iterables[iterableCount ++]).reconstituteOrigin();
                                break;
                            }
                            case ASTKind::RangeDecrBinding: {
                                iterableCount ++;
                                cond = module->add(ast.child(i).child(4).boolConst() ? ASTKind::GreaterEq : ASTKind::Greater, ast.childOrigin(i), InvalidScope, InvalidType,
                                    vars[i], iterables[iterableCount ++]).reconstituteOrigin();
                                break;
                            }
                            default:
                                unreachable("Not a valid binding: ", ast.child(i));
                        }
                        condition = condition ? module->add(ASTKind::And, ast.childOrigin(i), InvalidType, InvalidScope, condition, cond).reconstituteOrigin() : cond;
                    }

                    IndexedAST body = ast.indexedChild(ast.arity() - 1);
                    for (i64 i = i64(ast.arity()) - 2; i >= 0; i --) {
                        u32 breakIf = ast.child(i).kind() == ASTKind::IteratorBinding ? 2 : 5;
                        u32 continueUnless = ast.child(i).kind() == ASTKind::IteratorBinding ? 3 : 6;
                        if (!ast.child(i).child(continueUnless).missing()) // continue unless
                            body = module->add(ASTKind::If, ast.child(i).childOrigin(continueUnless), InvalidScope, InvalidType,
                                ast.child(i).indexedChild(continueUnless), body).reconstituteOrigin();
                        if (!ast.child(i).child(breakIf).missing()) // break if
                            body = module->add(ASTKind::Do, ast.childOrigin(i), InvalidScope, InvalidType,
                                    module->add(ASTKind::If, ast.child(i).childOrigin(breakIf), InvalidScope, InvalidType,
                                        ast.child(i).indexedChild(breakIf), module->add(ASTKind::Break, ast.child(i).childOrigin(breakIf), InvalidScope, InvalidType).reconstituteOrigin()).reconstituteOrigin(),
                                    body).reconstituteOrigin();
                        switch (ast.child(i).kind()) {
                            case ASTKind::IteratorBinding:
                                body = module->add(ASTKind::If, ast.childOrigin(i), InvalidScope, InvalidType,
                                    module->add(ASTKind::Is, ast.childOrigin(i), InvalidScope, InvalidType,
                                        module->add(ASTKind::CallMethod, ast.childOrigin(i), InvalidScope, InvalidType, Identifier(MethodPeek), vars[i]).reconstituteOrigin(),
                                        ast.child(i).indexedChild(0)).reconstituteOrigin(),
                                        body).reconstituteOrigin();
                                break;
                            case ASTKind::RangeIncrBinding:
                            case ASTKind::RangeDecrBinding:
                                body = module->add(ASTKind::If, ast.childOrigin(i), InvalidScope, InvalidType,
                                    module->add(ASTKind::Is, ast.childOrigin(i), InvalidScope, InvalidType, vars[i], ast.child(i).indexedChild(1)).reconstituteOrigin(), body).reconstituteOrigin();
                                break;
                            default:
                                unreachable("Not a valid binding: ", ast.child(i));
                        }
                    }

                    vec<IndexedAST> steps;
                    for (u32 i = 0; i < ast.arity() - 1; i ++) switch (ast.child(i).kind()) {
                        case ASTKind::IteratorBinding:
                            steps.push(module->add(ASTKind::Assign, ast.childOrigin(i), InvalidScope, InvalidType, vars[i],
                                module->add(ASTKind::CallMethod, ast.childOrigin(i), InvalidScope, InvalidType, Identifier(MethodNext), vars[i]).reconstituteOrigin()).reconstituteOrigin());
                            break;
                        case ASTKind::RangeIncrBinding:
                            steps.push(module->add(ASTKind::AddEq, ast.childOrigin(i), InvalidScope, InvalidType, vars[i], module->add(ASTKind::Unsigned, Constant::UnsignedConst(1)).positionless()).reconstituteOrigin());
                            break;
                        case ASTKind::RangeDecrBinding:
                            steps.push(module->add(ASTKind::SubEq, ast.childOrigin(i), InvalidScope, InvalidType, vars[i], module->add(ASTKind::Unsigned, Constant::UnsignedConst(1)).positionless()).reconstituteOrigin());
                            break;
                        default:
                            unreachable("Not a valid binding: ", ast.child(i));
                    }
                    IndexedAST step = steps.size() != 1 ? module->add(ASTKind::Do, ast.origin(), InvalidScope, InvalidType, steps).reconstituteOrigin() : steps[0];

                    ast = module->replace(ast, module->add(ASTKind::Do, ast.origin(), ast.scope()->parent, Void, setups,
                        module->add(ASTKind::For, ast.origin(), ast.scope(), Void, init, condition, body, step)));
                    auto loop = ast.child(ast.arity() - 1);
                    ast.scope()->owner = loop.node;
                    for (u32 i = 0; i < loop.arity(); i ++)
                        computeScopes(module, loop.scope(), loop.child(i));
                    // println("Unresolved loop is \n", Multiline(loop));
                    for (u32 i = 0; i < loop.arity(); i ++)
                        loop.setChild(i, resolveNode(loop.scope(), loop, loop.child(i)));
                    // println("Resolved loop is\n", Multiline(loop));
                    for (u32 i = 0; i < loop.arity(); i ++)
                        inferChild(ctx, function, loop, i);
                    // println("Inferred loop is\n", Multiline(loop));
                }
                refinedType.asVar().makeEqual(module->voidType());
                return RefineSuccess;
            }

            case ASTKind::Length:
            case ASTKind::GetIndex:
            case ASTKind::AddrIndex:
            case ASTKind::EnsureAddrIndex:
            case ASTKind::SetIndex:
            case ASTKind::GetIndices:
            case ASTKind::SetIndices: {
                Type srcType = inferredType(ctx, function, ast.child(0));
                Type baseType = dereferenceIfPointer(module, srcType, ast.kind() != ASTKind::GetIndex);

                bool didDereference = baseType.index != srcType.index;

                while (baseType.isVar()) {
                    Type assignment = canonicalTypeInBounds(baseType.types, baseType.asVar().lowerBound(), baseType.asVar().upperBound());
                    if (assignment.isPtr() && !didDereference) {
                        baseType = assignment = assignment.asPtr().elementType();
                        didDereference = true;
                        continue;
                    }
                    if (assignment == Bottom)
                        return NotEnoughInformation;
                    break;
                }

                Type elementType = tryGetElementTypeOf(module, baseType, ast.kind() != ASTKind::GetIndex);

                if (!elementType && baseType.isTuple()) switch (ast.kind()) {
                    case ASTKind::GetIndex:
                    case ASTKind::SetIndex:
                    case ASTKind::AddrIndex:
                    case ASTKind::EnsureAddrIndex: {
                        auto index = ast.child(1);
                        type_assert(index.kind() == ASTKind::Unsigned);
                        type_assert(index.uintConst() < baseType.asTuple().count());
                        ast.setChild(1, module->add(ASTKind::Field, FieldId(index.uintConst())));
                        auto fieldType = baseType.asTuple().fieldType(index.uintConst());
                        switch (ast.kind()) {
                            case ASTKind::GetIndex:
                                ast.setKind(ASTKind::GetField);
                                unify(fieldType, refinedType, ast, ctx);
                                break;
                            case ASTKind::SetIndex:
                                ast.setKind(ASTKind::SetField);
                                unify(refinedType, fieldType, ast, ctx);
                                unify(inferredType(ctx, function, ast.child(2)), refinedType, ast, ctx);
                                break;
                            case ASTKind::AddrIndex:
                                ast.setKind(ASTKind::AddrField);
                                unifySubstituting(fieldType, refinedType, ast, ctx);
                                break;
                            case ASTKind::EnsureAddrIndex:
                                refinedType = ast.type();
                                if (fieldType.isPtr()) {
                                    unifySubstituting(fieldType, refinedType, ast, ctx);
                                    ast.setKind(ASTKind::GetField);
                                } else {
                                    assert(refinedType.isPtr());
                                    unifySubstituting(fieldType, refinedType.asPtr().elementType(), ast, ctx);
                                    ast.setKind(ASTKind::AddrField);
                                }
                                break;
                            default:
                                unreachable("Invalid kind.");
                        }
                        return RefineSuccess;
                    }
                    case ASTKind::GetIndices:
                    case ASTKind::SetIndices: {
                        vec<FieldId> fields;
                        vec<TypeIndex> fieldTypes;
                        for (u32 i = 1; i < ast.arity() - (ast.kind() == ASTKind::SetIndices); i ++) {
                            auto index = ast.child(i);
                            type_assert(index.kind() == ASTKind::Unsigned);
                            type_assert(index.uintConst() < baseType.asTuple().count());
                            fieldTypes.push(baseType.asTuple().fieldTypeIndex(index.uintConst()));
                            ast.setChild(i, module->add(ASTKind::Field, FieldId(ast.child(i).uintConst())));
                        }
                        switch (ast.kind()) {
                            case ASTKind::GetIndices:
                                ast.setKind(ASTKind::GetFields);
                                unify(module->tupleType(fieldTypes), refinedType, ast, ctx);
                                break;
                            case ASTKind::SetIndices:
                                ast.setKind(ASTKind::SetFields);
                                unify(refinedType, module->tupleType(fieldTypes), ast, ctx);
                                unify(inferredType(ctx, function, ast.child(ast.arity() - 1)), refinedType, ast, ctx);
                                break;
                            default:
                                unreachable("Invalid kind.");
                        }
                        return RefineSuccess;
                    }
                    case ASTKind::Length: {
                        // Tuple length is a constant. Because it's a constant,
                        // we replace the whole shebang. Unfortunately we don't
                        // have the parent handy, so we need to wrap it in
                        // parentheses so we aren't left with a leaf node.

                        auto constant = module->add(ASTKind::Unsigned, Constant::UnsignedConst(baseType.asTuple().count())).withOrigin(ast.origin());
                        module->replace(ast, module->add(ASTKind::Paren, ast.origin(), ast.scope(), naturalType(constant), constant).reconstituteOrigin());
                        return RefineSuccess;
                    }
                    default:
                        unreachable("Invalid kind.");
                }

                if (!elementType) {
                    // Fall back to method call.
                    switch (ast.kind()) {
                        case ASTKind::Length:
                            ast = module->replace(ast, ASTKind::CallMethod, module->add(ASTKind::Ident, Identifier(MethodSize)).withOrigin(ast.origin()), ast.indexedChild(0));
                            break;
                        case ASTKind::GetIndex:
                            ast = module->replace(ast, ASTKind::CallMethod, module->add(ASTKind::Ident, Identifier(MethodGet)).withOrigin(ast.origin()), ast.indexedChild(0), ast.indexedChild(1));
                            break;
                        case ASTKind::AddrIndex:
                        case ASTKind::EnsureAddrIndex:
                            ast = module->replace(ast, ASTKind::CallMethod, module->add(ASTKind::Ident, Identifier(MethodAt)).withOrigin(ast.origin()), ast.indexedChild(0), ast.indexedChild(1));
                            break;
                        case ASTKind::SetIndex:
                            ast = module->replace(ast, ASTKind::CallMethod, module->add(ASTKind::Ident, Identifier(MethodSet)).withOrigin(ast.origin()), ast.indexedChild(0), ast.indexedChild(1), ast.indexedChild(2));
                            ast.setType(refinedType);
                            break;
                        default:
                            unreachable("Not an indexing op: ", ast.kind());
                    }
                    ast.setChild(0, resolveNode(ast.scope(), ast, ast.child(0)));
                    return refine(ctx, function, ast, refinedType);
                }

                if (ast.kind() == ASTKind::Length)
                    return RefineSuccess;

                if (ast.kind() == ASTKind::SetIndex)
                    unify(elementType, refinedType, ast, ctx);

                Type indexType = inferredType(ctx, function, ast.child(1));
                unify(indexType, module->topIntegerType(), ast, ctx);

                switch (ast.kind()) {
                    case ASTKind::SetIndex:
                        unify(refinedType, elementType, ast, ctx);
                        unify(inferredType(ctx, function, ast.child(2)), refinedType, ast, ctx);
                        break;
                    case ASTKind::GetIndex:
                        unify(elementType, refinedType, ast, ctx);
                        break;
                    case ASTKind::AddrIndex:
                        unifySubstituting(elementType, refinedType, ast, ctx);
                        break;
                    case ASTKind::EnsureAddrIndex:
                        refinedType = ast.type();
                        if (elementType.isPtr()) {
                            unifySubstituting(elementType, refinedType, ast, ctx);
                            ast.setKind(ASTKind::GetIndex);
                        } else {
                            assert(refinedType.isPtr());
                            unifySubstituting(elementType, refinedType.asPtr().elementType(), ast, ctx);
                            ast.setKind(ASTKind::AddrIndex);
                        }
                        break;
                    default:
                        unreachable("Invalid AST kind.");
                }
                return RefineSuccess;
            }

            case ASTKind::Tuple: {
                assert(hasSplat(ast));
                auto expansion = expandSplats(ctx, function, ast);
                if (expansion.didRefine == NotEnoughInformation)
                    return NotEnoughInformation;
                ast = expansion.newNode;
                vec<TypeIndex> fieldTypes;
                for (AST child : ast) {
                    auto varType = module->varType();
                    ctx.ensureResolved(varType);
                    unify(inferredType(ctx, function, child), varType, ast, ctx);
                    fieldTypes.push(varType.index);
                }
                auto tuple = module->tupleType(fieldTypes);
                unify(tuple, refinedType, ast, ctx);
                return RefineSuccess;
            }

            case ASTKind::List: {
                assert(hasSplat(ast));
                auto expansion = expandSplats(ctx, function, ast);
                if (expansion.didRefine == NotEnoughInformation)
                    return NotEnoughInformation;
                ast = expansion.newNode;
                auto varType = module->varType();
                for (AST child : ast)
                    unify(inferredType(ctx, function, child), varType, ast, ctx);
                if (ast.arity() == 0)
                    unify(module->sliceType(varType), refinedType, ast, ctx);
                else
                    unify(module->arrayType(varType, ast.arity()), refinedType, ast, ctx);
                return RefineSuccess;
            }

            case ASTKind::Construct: {
                assert(hasSplat(ast));
                auto expansion = expandSplats(ctx, function, ast);
                if (expansion.didRefine == NotEnoughInformation)
                    return NotEnoughInformation;
                ast = expansion.newNode;

                auto type = ast.type();
                if (type.isNum() || type == Char) {
                    type_assert(ast.arity() == 2);
                    ctx.checkLater(ast);
                    unifyInPlace(module->voidType(), refinedType, ast);
                    return RefineSuccess;
                }

                if (type.isPtr() || type.isSlice()) {
                    type_assert(ast.arity() == 2);
                    ctx.checkLater(ast);
                    unifyInPlace(module->voidType(), refinedType, ast);
                    return RefineSuccess;
                }

                if (type.isNamed()) {
                    // Named types can be constructed with a single parameter.

                    if (ast.arity() == 1) {
                        type_assert(type.asNamed().innerType() == Void);
                        unifyInPlace(module->voidType(), refinedType, ast);
                        return RefineSuccess;
                    }

                    type_assert(ast.arity() == 2);
                    auto valueType = inferredType(ctx, function, ast.child(1));
                    unify(valueType, type.asNamed().innerType(), ast, ctx);
                    unifyInPlace(module->voidType(), refinedType, ast);
                    return RefineSuccess;
                }

                if (type.isTuple()) {
                    type_assert(ast.arity() == type.asTuple().count() + 1);
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        auto valueType = inferredType(ctx, function, ast.child(i));
                        unify(valueType, type.asTuple().fieldType(i - 1), ast, ctx);
                    }
                    unifyInPlace(module->voidType(), refinedType, ast);
                    return RefineSuccess;
                }

                if (type.isStruct()) {
                    if (ast.arity() != type.asStruct().count() + 1)
                        type_error("Incorrect number of parameters for constructor ", ast);
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        auto valueType = inferredType(ctx, function, ast.child(i));
                        unify(valueType, type.asStruct().fieldType(i - 1), ast, ctx);
                    }
                    unifyInPlace(module->voidType(), refinedType, ast);
                    return RefineSuccess;
                }

                type_error("Invalid constructor call '", ast, "' for type '", type, "'.");
            }

            case ASTKind::EnsureFunction: {
                auto type = expand(ast.type());
                if (type.isVar())
                    type = canonicalTypeInBounds(type.types, type.asVar().lowerBound(), type.asVar().upperBound());
                if (type == Bottom)
                    return NotEnoughInformation;

                type_assert(type.isFunc());
                CallResolution resolution;
                if (ast.child(0).kind() == ASTKind::ResolvedOverloads)
                    resolution = refineOverloadedCall(ctx, function, EnsureFunctionProxy(ast, type.asFunc()));
                else
                    resolution = refineCall(ctx, function, EnsureFunctionProxy(ast, type.asFunc()));
                if (!resolution)
                    return RefineFailure;
                if (resolution.isIntrinsic())
                    type_error("Can't pass intrinsic method as function value.");
                auto funcType = module->type(resolution.type);
                assert(funcType.isFunc());
                unify(funcType, ast, ctx);
                unifyInPlace(module->voidType(), refinedType, ast);
                return RefineSuccess;
            }

            case ASTKind::Call:
            case ASTKind::CallMethod: {
                CallResolution resolution;

                if (hasSplat(ast)) {
                    auto expansion = expandSplats(ctx, function, ast);
                    if (expansion.didRefine == NotEnoughInformation)
                        return NotEnoughInformation;
                    ast = expansion.newNode;

                    bool indirect = ast.child(0).kind() != ASTKind::ResolvedFunction && !isOverloadedFunction(function, ast.child(0));
                    vec<TypeIndex> indirectArgs;
                    if (indirect) for (u32 i = 1; i < ast.arity(); i ++) {
                        if (isTypeParameter(function, ast.child(i)))
                            continue;
                        auto var = module->varType();
                        unify(inferredType(ctx, function, ast.child(i)), var, ast, ctx);
                        indirectArgs.push(var.index);
                    }

                    if (indirect) {
                        auto inferredFunc = module->funType(ast.type(), indirectArgs);
                        unify(inferredType(ctx, function, ast.child(0)), inferredFunc, ast, ctx);
                    }
                }

                if (isOverloadedFunction(function, ast.child(0))) {
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        if (isTypeParameter(function, ast.child(i)))
                            continue;
                        Type type = expand(inferredType(ctx, function, ast.child(i)));
                        if (type.isVar())
                            type = canonicalTypeInBounds(type.types, type.asVar().lowerBound(), type.asVar().upperBound());
                        if (type == Bottom)
                            return NotEnoughInformation;
                    }
                    resolution = refineOverloadedCall(ctx, function, RealCallProxy(ast));
                } else {
                    Type type = expand(inferredType(ctx, function, ast.child(0)));
                    if (type.isVar())
                        type = canonicalTypeInBounds(type.types, type.asVar().lowerBound(), type.asVar().upperBound());
                    if (!type.isFunc())
                        return NotEnoughInformation;
                    resolution = refineCall(ctx, function, RealCallProxy(ast));
                }
                if (!resolution && ast.kind() == ASTKind::CallMethod) {
                    auto arg = inferredType(ctx, function, ast.child(1));
                    auto dereffed = dereferenceIfPointer(module, arg, false);
                    AST prev = ast.child(1);
                    ast.setChild(1, module->add(ASTKind::Deref, ast.childOrigin(1), ast.scope(), dereffed, ast.indexedChild(1)));
                    if (isOverloadedFunction(function, ast.child(0)))
                        resolution = refineOverloadedCall(ctx, function, RealCallProxy(ast));
                    else
                        resolution = refineCall(ctx, function, RealCallProxy(ast));
                    if (!resolution)
                        ast.setChild(1, prev);
                }
                if (!resolution && ast.kind() == ASTKind::CallMethod) {
                    auto arg = inferredType(ctx, function, ast.child(1));
                    switch (ast.child(1).kind()) {
                        case ASTKind::Capture:
                            function->markCaptureByRef(ast.child(1).variable());
                            fallthrough;
                        case ASTKind::Local:
                        case ASTKind::Global:
                            ast.setChild(1, module->add(ASTKind::AddressOf, ast.childOrigin(1), ast.scope(), module->ptrType(eliminateRange(arg)), ast.indexedChild(1)));
                            break;
                        case ASTKind::GetIndex:
                            ast.child(1).setKind(ASTKind::AddrIndex);
                            ast.child(1).setType(arg = module->ptrType(eliminateRange(arg)));
                            if (ast.child(1).child(0).kind() == ASTKind::Capture)
                                function->markCaptureByRef(ast.child(1).child(0).variable());
                            break;
                        case ASTKind::GetField:
                            ast.child(1).setKind(ASTKind::AddrField);
                            ast.child(1).setType(arg = module->ptrType(eliminateRange(arg)));
                            if (ast.child(1).child(0).kind() == ASTKind::Capture)
                                function->markCaptureByRef(ast.child(1).child(0).variable());
                            break;
                        default: {
                            auto type = eliminateRange(arg);
                            AST binding;
                            if (ast.function())
                                binding = module->add(ASTKind::Bind, ast.childOrigin(1), ast.scope(), type, module->addTempNode(ast.function(), type.index), ast.indexedChild(1));
                            else
                                binding = module->add(ASTKind::Bind, ast.childOrigin(1), ast.scope(), type, module->addTempNode(nullptr, type.index), ast.indexedChild(1));
                            ast.setChild(1, module->add(ASTKind::AddressOf, ast.childOrigin(1), ast.scope(), module->ptrType(type), binding.reconstituteOrigin()));
                            break;
                        }
                    }
                    if (isOverloadedFunction(function, ast.child(0)))
                        resolution = refineOverloadedCall(ctx, function, RealCallProxy(ast));
                    else
                        resolution = refineCall(ctx, function, RealCallProxy(ast));
                }
                if (!resolution)
                    type_error("Failed to resolve call ", ast);

                FunctionType funcType;

                if (resolution.isIntrinsic() && resolution.intrinsic->isGeneric) {
                    Constraints constraints(module, module->types, ctx.constraints->depth + 1);
                    InferenceContext intrinsicCtx;
                    intrinsicCtx.constraints = &constraints;
                    intrinsicCtx.lateChecks = ctx.lateChecks;
                    intrinsicCtx.lateResolves = ctx.lateResolves;
                    intrinsicCtx.instantiatedFunctions = ctx.instantiatedFunctions;
                    intrinsicCtx.parent = &ctx;

                    u32 nonTypeParameterCount = 0;
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        if (!isTypeParameter(function, ast.child(i)))
                            nonTypeParameterCount ++;
                    }

                    Type funcType = module->type(resolution.intrinsic->intrinsic.typeFactory(intrinsicCtx, module, nonTypeParameterCount));
                    if UNLIKELY(config::verboseInstantiation)
                        println("[TYPE]\tInstantiated intrinsic ", module->str(resolution.intrinsic->name), " in call ", ast, " with type ", funcType);
                    nonTypeParameterCount = 0;
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        if (isTypeParameter(function, ast.child(i)))
                            continue;
                        ast.setChild(1 + nonTypeParameterCount, ast.child(i));
                        auto arg = inferredType(ctx, function, ast.child(i));
                        auto parameterType = funcType.asFunc().parameterType(nonTypeParameterCount ++);
                        unify(arg, parameterType, ast, intrinsicCtx);
                    }
                    ast.setArity(1 + nonTypeParameterCount);
                    unify(funcType.asFunc().returnType(), ast, intrinsicCtx);
                    if (!funcType.isConcrete())
                        intrinsicCtx.ensureResolved(funcType);

                    refineGraph(module, intrinsicCtx, &ctx);

                    ast.setKind(ASTKind::Call); // These will be truly indistinguishable from this point forward.
                    ast.setChild(0, module->add(ASTKind::ResolvedFunction, resolution.intrinsic));
                    ctx.checkLater(ast);
                    return RefineSuccess;
                } else if (resolution.intrinsic) {
                    funcType = resolution.intrinsic->type().asFunc();
                    ast.setChild(0, module->add(ASTKind::ResolvedFunction, resolution.intrinsic));
                    ctx.checkLater(ast);
                } else
                    funcType = module->type(resolution.type).asFunc();

                // At this point, if our call passed type parameters, they've
                // outlived their use. For convenience we eliminate these
                // children from the node so later passes don't have to skip
                // them.
                u32 nonTypeParameterCount = 0;
                for (u32 i = 1; i < ast.arity(); i ++) {
                    if (isTypeParameter(function, ast.child(i)))
                        continue; // At this point we're just doing the last unification to set our constraints in stone, we can skip over type parameters.
                    ast.setChild(1 + nonTypeParameterCount, ast.child(i));
                    auto arg = inferredType(ctx, function, ast.child(i));
                    auto parameterType = funcType.asFunc().parameterType(nonTypeParameterCount ++);
                    unify(arg, parameterType, ast, ctx);
                }
                ast.setArity(1 + nonTypeParameterCount);
                unify(funcType.asFunc().returnType(), ast, ctx);
                ast.setKind(ASTKind::Call); // These will be truly indistinguishable from this point forward.
                return RefineSuccess;
            }

            case ASTKind::Match: {
                auto result = RefineSuccess;
                Type baseType = expand(refinedType);
                for (AST matchCase : ast.children(1)) {
                    AST check = matchCase.child(0);
                    AST body = matchCase.child(1);
                    if (!check.missing()) {
                        auto result = refinePattern(ctx, function, baseType, check);
                        if (result != RefineSuccess)
                            return result;
                    }
                }
                return result;
            }

            case ASTKind::Is:
            case ASTKind::VarDecl: {
                Type baseType = expand(refinedType);

                AST pattern = ast.child(1);
                return refinePattern(ctx, function, baseType, pattern);
            }

            default:
                // All other nodes are fine relying on subtype constraints, for
                // now. So we can just assume there's nothing to refine. Really
                // we shouldn't even be here, but it probably doesn't matter.
                return RefineSuccess;
        }
    }

    struct SCCNode {
        ConstraintIndex index;
        ConstraintIndex lowLink : 31;
        u32 onStack : 1;
    };

    using StrongConnectFunc = void(Constraints&, const_slice<ConstraintIndex>);

    void resolveSubtypeCycle(Constraints& constraints, const_slice<ConstraintIndex> cycle) {
        TypeSystem* types = constraints.types;
        ::set<ConstraintIndex> group;
        for (ConstraintIndex i : cycle)
            group.insert(constraints.expand(i));
        if (group.size() == 1)
            return;

        // When we find a subtype cycle, we know that due to the transitivity
        // of subtyping, all types in the cycle must be strictly equal. To
        // apply this result, we use the below algorithm. From the types in the
        // cycle, we pick the first non-variable type to represent the whole
        // cycle, or the first variable type if no non-variable types are in
        // the cycle.
        //
        // For all variables in the cycle, we transfer their constraints to the
        // result type, whether it's concrete or not - we'll shake out whether
        // these constraints are satisfiable later in inference. For all
        // non-variable types, they must be strictly equal to each other, since
        // we aren't allowed to change them. When transferring constraints, we
        // skip any constraints that depend on other elements of the cycle. For
        // subtyping constraints, this is straightforward - we already found
        // the cycle by exploring subtype constraints, and equality implies
        // subtyping in both directions, so as long as we assert the types in
        // the cycle are equal all subtype edges between types are implicitly
        // held. It's a little less obvious why we can do this for ordering
        // edges too, maybe. If a type in the cycle has an ordering constraint
        // on another type in the cycle, then we no longer need to refine its
        // type independently, since we now know at least one other type that
        // it is strictly equal to. So as long as we have a path to figure out
        // at least one type, through one external ordering constraint, we know
        // all the others in the cycle. Thus, all ordering constraints between
        // elements of the cycle are moot.

        Type result = types->invalidType();
        ConstraintIndex resultIndex = InvalidConstraint;
        vec<Constraint> newConstraints;
        bool foundAnyOrderedBesidesResult = false;
        for (ConstraintIndex index : group) {
            Type type = expand(types->get(constraints.constrainedTypes[index]));
            if (!result) {
                result = type;
                resultIndex = index;
                for (Constraint constraint : constraints.constraints[index]) if (!group.contains(constraint.index))
                    newConstraints.push(constraint);
            } else if (!type.isVar()) {
                if (result.isVar()) {
                    ConstraintIndex lower = constraints.index(result.asVar().lowerBound());
                    newConstraints.push({ .index = lower, .kind = Constraint::Subtype });
                    constraints.constrainType(type, result.asVar().upperBound());

                    result.asVar().makeEqual(type);
                    constraints.constraints[resultIndex].forwardTo(index);
                    result = type;
                    resultIndex = index;
                } else if (result != type)
                    type_error("[TYPE]\tFailed to satisfy equality requirement between types ", type, " and ", result, " which share a cycle.");
            } else {
                for (Constraint constraint : constraints.constraints[index]) if (!group.contains(constraint.index))
                    newConstraints.push(constraint);
                foundAnyOrderedBesidesResult = constraints.constraints[index].doesNeedRefinement() || foundAnyOrderedBesidesResult;
                if (result.isVar()) {
                    Type lowerBound = leastCommonSupertype(result.asVar().lowerBound(), type.asVar().lowerBound(), nullptr, InPlace);
                    type_assert(lowerBound);
                    result.asVar().setLowerBound(lowerBound);
                    Type upperBound = greatestCommonSubtype(result.asVar().upperBound(), type.asVar().upperBound(), nullptr, InPlace);
                    type_assert(upperBound);
                    result.asVar().setUpperBound(upperBound);
                } else {
                    ConstraintIndex lower = constraints.index(type.asVar().lowerBound());
                    newConstraints.push({ .index = lower, .kind = Constraint::Subtype });
                    constraints.constrainType(result, type.asVar().upperBound());
                }
                type.asVar().makeEqual(result);
                constraints.constraints[index].forwardTo(resultIndex);
            }
        }

        assert(result);
        assert(resultIndex != InvalidConstraint);
        constraints.constraints[resultIndex].clear();

        if (foundAnyOrderedBesidesResult) {
            // If there were elements of the cycle that need to be refined, but
            // whose ordering edges we're about to strip, then we do something
            // special: record this cycle, and record its index as the first
            // constraint.

            if UNLIKELY(constraints.constraints[resultIndex].hasRefinementList) {
                // In the unlikely case we already have a refinement list, add
                // its elements to the group.
                auto& list = constraints.constraints[resultIndex].refinementList(constraints);
                for (ConstraintIndex i : list)
                    group.insert(i);

                if UNLIKELY(config::verboseUnify >= 3) {
                    print("[TYPE]\tMaintaining existing refinement list [");
                    bool first = true;
                    for (ConstraintIndex i : list) {
                        if (!first) print(", ");
                        first = false;
                        print(types->get(constraints.constrainedTypes[i]));
                    }
                    println("] for result variable ", types->get(constraints.constrainedTypes[resultIndex]));
                }
            }

            for (ConstraintIndex i : group) if UNLIKELY(constraints.constraints[i].hasRefinementList) {
                // And, if any other elements of our group have a refinement
                // list, we want to remove it and add it to ours.

                auto& list = constraints.constraints[i].refinementList(constraints);
                for (ConstraintIndex j : list) {
                    assert(!constraints.constraints[j].hasRefinementList);
                    group.insert(j);
                }

                if UNLIKELY(config::verboseUnify >= 3) {
                    print("[TYPE]\tStealing refinement list [");
                    bool first = true;
                    for (ConstraintIndex j : list) {
                        if (!first) print(", ");
                        first = false;
                        print(types->get(constraints.constrainedTypes[j]));
                    }
                    println("] from variable ", types->get(constraints.constrainedTypes[i]));
                }

                constraints.constraints[i].dropRefinementList(constraints);
            }

            auto& list = constraints.constraints[resultIndex].ensureRefinementList(constraints);
            list.clear();
            for (ConstraintIndex i : group) if (i != resultIndex && constraints.constraints[i].doesNeedRefinement())
                list.push(i);

            if UNLIKELY(config::verboseUnify >= 3) {
                println("[TYPE]\tResult is ", result, " with index ", result.index);
                print("[TYPE]\tFinal refinement list for result type ", result, " is [");
                bool first = true;
                for (ConstraintIndex i : list) {
                    if (!first) print(", ");
                    first = false;
                    print(types->get(constraints.constrainedTypes[i]), " (", constraints.constrainedTypes[i], ")");
                }
                println("]");
            }
        }

        for (Constraint constraint : newConstraints)
            constraints.constraints[resultIndex].add(constraint);
    }

    void resolveOrderingCycle(Constraints& constraints, const_slice<ConstraintIndex> cycle) {
        TypeSystem* types = constraints.types;
        ::set<ConstraintIndex> group;
        for (ConstraintIndex i : cycle)
            group.insert(constraints.expand(i));

        // Ordering cycles are kinda weird, because we basically have no good
        // way to handle them. We're going to have to pick some node from the
        // cycle to refine with incomplete information, and just hope that it
        // works out. But this is already handled by the topological sort we do
        // later, so for now, we just remove these edges since they don't do
        // anything other than confuse the inference algorithm.
        //
        // Honestly, are these even possible? It seems like it'd be pretty hard
        // since ordering edges almost always (always?) point from child nodes
        // to parent nodes.

        for (ConstraintIndex node : cycle)
            constraints.constraints[node].removeIf([&](Constraint constraint) -> bool { return constraint.kind == Constraint::Order && group.contains(constraint.index); });
    }

    void strongconnect(Constraints& constraints, ConstraintIndex node, vec<SCCNode, 31>& nodes, vec<ConstraintIndex>& stack, u32& index, vec<ConstraintIndex, 32>& cycles) {
        TypeSystem* types = constraints.types;

        nodes[node].index = nodes[node].lowLink = index ++;
        nodes[node].onStack = 1;
        stack.push(node);
        for (Constraint& edge : constraints.constraints[node]) {
            if (edge.kind == Constraint::Order)
                continue;
            edge.index = constraints.expand(edge.index);
            if (nodes[edge.index].index == InvalidConstraint) {
                strongconnect(constraints, edge.index, nodes, stack, index, cycles);
                nodes[node].lowLink = min(nodes[node].lowLink, nodes[edge.index].lowLink);
            } else if (nodes[edge.index].onStack)
                nodes[node].lowLink = min(nodes[node].lowLink, nodes[edge.index].index);
        }

        if (nodes[node].lowLink == nodes[node].index) {
            if (stack.back() == node) {
                if UNLIKELY(config::verboseUnify >= 2)
                    println("[TYPE]\tFound constrained type ", types->get(constraints.constrainedTypes[node]), " that is not a member of any cycle.");

                // SCC of one, nothing more to be done.
                nodes[stack.back()].onStack = 0;
                stack.pop();
                return;
            }

            ConstraintIndex edge;
            u32 initialCycles = cycles.size();
            ConstraintIndex n;
            do {
                n = stack.pop();
                nodes[n].onStack = false;
                cycles.push(n);
            } while (n != node);
            cycles.push(cycles.size() - initialCycles);

            if UNLIKELY(config::verboseUnify >= 1) {
                const_slice<ConstraintIndex> cycle = cycles[{initialCycles, cycles.size() - 1}];
                print("[TYPE]\tFound strongly-connected group of ", cycle.size(), " types: ");
                bool first = true;
                for (ConstraintIndex node : cycle) {
                    if (!first) print(", ");
                    first = false;
                    print(types->get(constraints.constrainedTypes[node]));
                }
                println();
            }
        }
    }

    void scc(Constraints& constraints, vec<ConstraintIndex, 32>& cycles) {
        // Finds all strongly-connected components in the graph, i.e. variables
        // that have cyclic subtyping requirements, and turns them into
        // equality classes. We use Tarjan's algorithm because it only requires
        // us to know about one direction of edge, whereas Kosaraju-Shirar's
        // also requires knowing about incoming ones.

        vec<SCCNode, 31> nodes;
        vec<ConstraintIndex> stack;
        nodes.expandTo(constraints.constraints.size(), SCCNode { InvalidConstraint, 0, 0 });
        u32 index = 0;

        for (ConstraintIndex i = 0; i < nodes.size(); i ++) {
            ConstraintIndex expanded = constraints.expand(i);
            if (nodes[expanded].index == InvalidConstraint)
                strongconnect(constraints, expanded, nodes, stack, index, cycles);
        }
    }

    void toposort(Constraints& constraints, biasedset<128>& tempMarks, biasedset<128>& permMarks, vec<ConstraintIndex, 32>& order, ConstraintIndex node) {
        if (permMarks[node])
            return;
        if (tempMarks[node]) {
            // It's some sort of backedge, which means we have a cycle. We know
            // this can't be an ordering cycle, because we eliminated those
            // before reaching this point. But we do record it in the order,
            // since we want each type to be visited as early as possible so
            // that we maximally discover all type information before refining
            // an order-dependent node.
            order.push(node);
            return;
        }

        tempMarks.on(node);
        Type type = constraints.types->get(constraints.constrainedTypes[node]);
        for (Constraint& other : constraints.constraints[node]) {
            other.index = constraints.expand(other.index);

            if (permMarks[other.index])
                continue;
            if (tempMarks[other.index]) {
                order.push(other.index);
                continue;
            }
            toposort(constraints, tempMarks, permMarks, order, other.index);
        }

        permMarks.on(node);
        order.push(node);
    }

    void cleanUpOrder(vec<ConstraintIndex, 32>& order) {
        // This function removes duplicate nodes from the ordering, since we
        // may have duplicates in the order if there were cycles in the
        // combined ordering/subtyping graph.
        biasedset<128> visited;
        ConstraintIndex* writer = order.begin();
        ConstraintIndex* reader = writer;
        while (reader < order.end()) {
            if (!visited[*reader]) {
                *writer ++ = *reader;
                visited.on(*reader);
            }
            reader ++;
        }
        order.trim(reader - writer);
    }

    void tryMarkConcrete(Type type) {
        if (type.isConcrete())
            return;
        switch (type.kind()) {
            case TypeKind::Var:
                if (type.asVar().isEqual()) {
                    Type inner = expand(type);
                    tryMarkConcrete(inner);
                    type.firstWord().isConcrete = inner.isConcrete();
                }
                break;
            case TypeKind::Pointer: {
                Type element = type.asPtr().elementType();
                tryMarkConcrete(element);
                type.firstWord().isConcrete = element.isConcrete();
                break;
            }
            case TypeKind::Slice: {
                Type element = type.asSlice().elementType();
                tryMarkConcrete(element);
                type.firstWord().isConcrete = element.isConcrete();
                break;
            }
            case TypeKind::Array: {
                Type element = type.asArray().elementType();
                tryMarkConcrete(element);
                type.firstWord().isConcrete = element.isConcrete();
                break;
            }
            case TypeKind::Tuple: {
                auto tupleType = type.asTuple();
                bool allConcrete = true;
                for (u32 i = 0; i < tupleType.count(); i ++) {
                    tryMarkConcrete(tupleType.fieldType(i));
                    if (!tupleType.fieldType(i).isConcrete()) {
                        allConcrete = false;
                        break;
                    }
                }
                type.firstWord().isConcrete = allConcrete;
                break;
            }
            case TypeKind::Function: {
                auto funcType = type.asFunc();
                tryMarkConcrete(funcType.returnType());
                bool allConcrete = funcType.returnType().isConcrete();
                if (allConcrete) for (u32 i = 0; i < funcType.parameterCount(); i ++) {
                    tryMarkConcrete(funcType.parameterType(i));
                    if (!funcType.parameterType(i).isConcrete()) {
                        allConcrete = false;
                        break;
                    }
                }
                type.firstWord().isConcrete = allConcrete;
                break;
            }
            case TypeKind::Named: {
                auto namedType = type.asNamed();
                if (namedType.isGeneric()) {
                    bool allConcrete = true;
                    for (u32 i = 0; i < namedType.typeParameterCount(); i ++) {
                        tryMarkConcrete(namedType.typeParameter(i));
                        if (!namedType.typeParameter(i).isConcrete()) {
                            allConcrete = false;
                            break;
                        }
                    }
                    type.firstWord().isConcrete = allConcrete;
                }
                break;
            }
            case TypeKind::Struct: {
                auto structType = type.asStruct();
                if (structType.isGeneric()) {
                    bool allConcrete = true;
                    for (u32 i = 0; i < structType.typeParameterCount(); i ++) {
                        tryMarkConcrete(structType.typeParameter(i));
                        if (!structType.typeParameter(i).isConcrete()) {
                            allConcrete = false;
                            break;
                        }
                    }
                    type.firstWord().isConcrete = allConcrete;
                }
                break;
            }
            case TypeKind::Union: {
                auto unionType = type.asUnion();
                if (unionType.isGeneric()) {
                    bool allConcrete = true;
                    for (u32 i = 0; i < unionType.typeParameterCount(); i ++) {
                        tryMarkConcrete(unionType.typeParameter(i));
                        if (!unionType.typeParameter(i).isConcrete()) {
                            allConcrete = false;
                            break;
                        }
                    }
                    type.firstWord().isConcrete = allConcrete;
                }
                break;
            }
            default:
                break;
        }
    }

    void refineGraph(Module* module, InferenceContext& ctx, InferenceContext* parent) {
        // This is a beastly function, and contains the bulk of the actual
        // inference algorithm. From infer(), we have a constraint graph
        // containing both (1) subtype-supertype edges between types, and
        // (2) intertype dependencies that exist independently of subtyping.
        //
        // The task of this function is, at the top level, to take the inferred
        // types from the previous pass and refine/finalize them for later
        // passes. Broadly, we do this via an iterative deepening search. Based
        // on the available dependency edge information, we create "epochs",
        // where we search upwards from root types (those that have no
        // supertype constraints targeting them) until we find a frontier of
        // nodes that have dependency constraints. Once we have found this
        // frontier, we take all types that didn't have any dependencies and
        // attempt to resolve them. Since we essentially know the final lower
        // bound of each type in this epoch by this point, if we know we'd
        // pick the lower bound of the variable when concretifying the type
        // (i.e. those for which canonicalTypeInBounds(lb, ub) returns lb) we
        // can concretify it to its lower bound. Otherwise, we have to leave
        // the type in the constraint graph.

        Constraints& constraints = *ctx.constraints;
        TypeSystem* types = constraints.types;
        u32 numVisited = 0;

        // Now we need to eliminate any initial cycles in the dependency graph.
        // We do two passes, first reducing any cycles in the subtype relation
        // to equivalence classes, then cataloguing any remaining cycles in the
        // ordering graph.

        vec<ConstraintIndex, 32> cycles;
        scc(constraints, cycles);
        i64 i = i64(cycles.size()) - 1;
        while (i >= 0) {
            u32 size = cycles[i];
            const_slice<ConstraintIndex> cycle = cycles[{u32(i - size), u32(i)}];
            resolveSubtypeCycle(constraints, cycle);
            i -= size + 1;
        }
        biasedset<128> nonForwarded;
        for (ConstraintIndex i : indices(constraints.constraints)) if (!constraints.constraints[i].isForwarded())
            nonForwarded.on(i);

        // if UNLIKELY(config::printInferredTreeAfterEachPass) {
        //     println("| Module after cycle elimination: ");
        //     println("*---------------------------------");
        //     module->print(module->compilation), println();
        // }

        // Now we follow the previously computed order and refine our previous
        // inferences. We do this by two main tactics:
        //
        //  - For each subtype of a node, we refine the lower bound to the
        //    least common supertype of the existing lower bound and the
        //    subtype.
        //
        //  - Then, if we had any ordering constraints, we refine() the node
        //    to try and pick a more specific type based on the information we
        //    now know.
        //
        // Once we have exhausted these for a node, we should know everything
        // there is to know about the lower bound of a type variable. If the
        // currently known lower bound is such that we will never pick the
        // upper bound when concretifying, we can substitute that lower bound
        // for the type variable and simplify the rest of the inference.

        auto processSubtypeConstraint = [&](Type type, Constraint& constraint) -> bool {
            constraint.index = constraints.expand(constraint.index);
            if (constraint.kind == Constraint::Order)
                return false;

            auto substituteFlag = constraint.kind == Constraint::Substitute ? MustSubstitute : NoUnifyFlags;

            Type other = expand(constraints.types->get(constraints.constrainedTypes[constraint.index]));
            bool shouldRemove = other.isConcrete() || type.isConcrete();
            if UNLIKELY(config::verboseUnify >= 3)
                println("[TYPE]\tTrying to apply subtype constraint against ", other, " to constrained type ", type);

            if (type.index == other.index)
                return shouldRemove;

            bool isVar = type.isVar(), otherVar = other.isVar();
            Type bound = expand(type);
            if (type.isVar())
                bound = type.asVar().lowerBound();
            if (other.unifyOnto(type, nullptr, InPlace) == UnifyFailure)
                type_error("Failed to unify ", other, " onto ", type, " in-place.");
            if (substituteFlag && !isNominal(bound.kind())) {
                if (type.unifyOnto(other, nullptr, InPlace) == UnifyFailure)
                    type_error("Failed to unify ", type, " onto ", other, " in-place.");
            }
            return shouldRemove;
        };

        vec<ConstraintIndex, 32> order;
        biasedset<128> tempMarks, permMarks;
        ctx.order = &order;
        for (ConstraintIndex i : nonForwarded) {
            assert(!constraints.constraints[i].isForwarded());
            if (!permMarks[i])
                toposort(constraints, tempMarks, permMarks, order, i);
        }
        cleanUpOrder(order);

        vec<pair<TypeIndex, TypeIndex>, 32> orderVarTypes;

        u32 iterations = 0;
        while (constraints.graphChanged) {
            constraints.graphChanged = false;

            orderVarTypes.clear();
            orderVarTypes.expandTo(order.size(), pair<TypeIndex, TypeIndex> { InvalidType, InvalidType });
            for (auto [i, n] : enumerate(order)) {
                Type type = types->get(constraints.constrainedTypes[i]);
                if (type.isVar())
                    orderVarTypes[i] = { type.asVar().lowerBound().index, type.asVar().upperBound().index };
            }

            if (UNLIKELY(config::printTypeConstraints))
                printTypeConstraints(module->types, &constraints);

            // We know the graph no longer holds any ordering or subtype cycles.
            // There still might be some cycles in the combined graph, but these
            // mostly aren't a problem, since they represent cases where we have to
            // make typing decisions based on incomplete information.

            if UNLIKELY(config::verboseUnify >= 1) {
                println("[TYPE]\n[TYPE]\tBeginning constraint graph iteration ", iterations + 1, ", solving ", order.size(), " constrained types.\n[TYPE]");
            }

            if UNLIKELY(config::verboseUnify >= 3) {
                println("[TYPE]\tOrder of types:");
                for (ConstraintIndex i : order) {
                    Type t = types->get(constraints.constrainedTypes[i]);
                    print("[TYPE]\t - ", t);
                    if (constraints.constraints[i].hasRefinementList) {
                        print(" with refinement list [");
                        const auto& list = constraints.constraints[i].refinementList(constraints);
                        for (u32 i = 0; i < list.size(); i ++) {
                            if (i > 0) print(", ");
                            print(types->get(constraints.constrainedTypes[list[i]]));
                        }
                        print("]");
                    }
                    println();
                }
            }

            for (ConstraintIndex i : reversed(order)) {
                // Do a pass in reverse to try and inform the upper bounds of our
                // type variables. We don't refine any nodes here, but do as much
                // unification as we can.
                Type type = expand(constraints.types->get(constraints.constrainedTypes[i]));
                tryMarkConcrete(type);

                if UNLIKELY(config::verboseUnify >= 3)
                    println("[TYPE]\tConsidering constraints on type ", type);
                constraints.constraints[i].removeIf([&](Constraint constraint) -> bool {
                    return processSubtypeConstraint(type, constraint);
                });
            }

            u32 initialOrderSize = order.size();
            u32 keptConstraints = 0;
            for (u32 k = 0; k < initialOrderSize; k ++) {
                ConstraintIndex i = order[k];

                // It's important to remember the original type, since once we
                // expand, we will potentially have lost any variable provenance.
                Type origType = constraints.types->get(constraints.constrainedTypes[i]);
                if UNLIKELY(config::verboseUnify >= 3)
                    println("[TYPE]\tConsidering constraints on type ", origType);
                Type type = expand(origType);

                // First we make sure we're greater than all of our subtypes...

                for (Constraint constraint : constraints.constraints[i]) {
                    if (constraint.kind == Constraint::Order)
                        continue;
                    processSubtypeConstraint(type, constraint);
                }

                // Next, on the first iteration, if we had any ordering
                // constraints, we know we need to be refined. So we refine()
                // the owner of this type.

                bool preserveOrderingConstraints = false;

                if (constraints.constraints[i].doesNeedRefinement()) {
                    assert(origType.isVar());
                    assert(origType.asVar().hasOwner());

                    AST ast = origType.asVar().owner();
                    assert(!ast.isLeaf());
                    switch (refine(ctx, ast.function(), ast, type)) {
                        case RefineSuccess:
                            break;
                        case RefineFailure:
                            type_error("Couldn't refine node ", ast, " after inferring type ", type);
                        case NotEnoughInformation:
                            if UNLIKELY(config::verboseUnify > 3)
                                println("[TYPE]\tDeferring refinement of type ", origType, " and node ", ast, " due to lacking information.");
                            preserveOrderingConstraints = true;
                            break;
                    }
                }

                // On a similar note, we need to handle the case where this type
                // has a refinement list. This will happen if our type doesn't need
                // refinement, but another type that does need refinement was
                // forwarded to it.

                if UNLIKELY(constraints.constraints[i].hasRefinementList) {
                    auto& list = constraints.constraints[i].refinementList(constraints);

                    if UNLIKELY(config::verboseUnify >= 3) {
                        print("[TYPE]\tType ", origType, " has refinement list [");
                        for (u32 i = 0; i < list.size(); i ++) {
                            if (i > 0) print(", ");
                            print(types->get(constraints.constrainedTypes[list[i]]));
                        }
                        println("]");
                    }

                    bitset<128> toKeep;
                    for (const auto& [i, c] : enumerate(list)) {
                        Type origType = constraints.types->get(constraints.constrainedTypes[c]);
                        assert(origType.isVar());
                        assert(origType.asVar().hasOwner());
                        AST ast = origType.asVar().owner();
                        assert(!ast.isLeaf());
                        switch (refine(ctx, ast.function(), ast, type)) {
                            case RefineSuccess:
                                break;
                            case RefineFailure:
                                type_error("Couldn't refine node ", ast, " after inferring type ", type);
                            case NotEnoughInformation:
                                if UNLIKELY(config::verboseUnify > 3)
                                    println("[TYPE]\tDeferring refinement of type ", origType, " and node ", ast, " due to lacking information.");
                                preserveOrderingConstraints = true;
                                toKeep.on(i);
                                break;
                        }
                    }

                    if (!toKeep.count())
                        constraints.constraints[i].dropRefinementList(constraints);
                    else {
                        preserveOrderingConstraints = true;
                        constraints.constraints[i].refinementList(constraints).removeIfIndexed([&](u32 i, ConstraintIndex) -> bool {
                            return !toKeep[i];
                        });
                    }
                }

                // Trim any unnecessary constraints from our list.

                type = expand(type);
                bool isConcrete = type.isConcrete();
                constraints.constraints[i].removeIf([&](Constraint constraint) -> bool {
                    if (constraint.kind == Constraint::Order && !preserveOrderingConstraints)
                        return true;
                    Type other = types->get(constraints.constrainedTypes[constraint.index]);
                    if (isConcrete && other.isConcrete())
                        return true;
                    return false;
                });
                if (!preserveOrderingConstraints)
                    constraints.constraints[i].needsRefinement = false;
            }

            if (order.size() > initialOrderSize || iterations == 0)
                constraints.graphChanged = true;

            for (auto [i, p] : enumerate(orderVarTypes)) {
                Type type = types->get(constraints.constrainedTypes[i]);
                if (type.isVar()) {
                    if (type.asVar().lowerBound().index != p.first) {
                        constraints.graphChanged = true;
                        break;
                    }
                    if (type.asVar().upperBound().index != p.second) {
                        constraints.graphChanged = true;
                        break;
                    }
                }
            }

            if (constraints.graphChanged) {
                nonForwarded.clear();
                order.clear();
                permMarks.clear(), tempMarks.clear();
                for (ConstraintIndex i : indices(constraints.constraints)) if (!constraints.constraints[i].isForwarded()) {
                    Type type = types->get(constraints.constrainedTypes[i]);
                    if (type.isVar() && type.asVar().isEqual()) {
                        auto other = constraints.index(expand(type));
                        nonForwarded.on(other);
                        if (constraints.constraints[i].hasRefinementList) {
                            const auto& list = constraints.constraints[i].refinementList(constraints);
                            constraints.constraints[other].ensureRefinementList(constraints).append(list);
                            if UNLIKELY(config::verboseUnify >= 3) {
                                print("[TYPE]\tAppended refinement list [");
                                for (u32 i = 0; i < list.size(); i ++) {
                                    if (i > 0) print(", ");
                                    print(types->get(constraints.constrainedTypes[list[i]]));
                                }
                                println("] from type ", type, " to constrained type ", expand(type));
                            }
                            constraints.constraints[i].dropRefinementList(constraints);
                        }
                        if (constraints.constraints[i].doesNeedRefinement()) {
                            constraints.constraints[other].ensureRefinementList(constraints).push(i);
                            if UNLIKELY(config::verboseUnify >= 3)
                                println("[TYPE]\tAppended type ", type, " to refinement list of ", expand(type));
                        }
                        if UNLIKELY(config::verboseUnify >= 3)
                            println("[TYPE]\tForwarding ", constraints.constraints[i].size(), " constraints on type ", type, " to type ", expand(type));
                        for (u32 j = 0; j < constraints.constraints[i].size(); j ++)
                            constraints.constraints[other].add(constraints.constraints[i][j]);
                        constraints.constraints[i].forwardTo(other);
                    } else
                        nonForwarded.on(i);
                }
                for (ConstraintIndex i : nonForwarded) {
                    if (!permMarks[i])
                        toposort(constraints, tempMarks, permMarks, order, i);
                }
                cleanUpOrder(order);
            }

            iterations ++;
        }

        if (parent) {
            // If we have a parent (which occurs if we are a generic function
            // instantiation), then we want to tell the parent about any
            // remaining subtype constraints in our graph it needs to be aware
            // of.
            nonForwarded.clear();
            if UNLIKELY(config::verboseUnify >= 3)
                println("[TYPE]\tPropagating constraints out to parent constraint graph:");
            for (ConstraintIndex i : order) {
                nonForwarded.on(i);
                Type t = expand(types->get(ctx.constraints->constrainedTypes[i]));
                bool tConcrete = t.isConcrete();
                ConstraintIndex outer = ctx.constraints->outerIndices[i].index();
                ConstraintIndex outerList;
                if (outer == InvalidConstraint || ctx.constraints->outerIndices[i].depth() != parent->constraints->depth) {
                    types->constraintNodes[t.index] = {};
                    outer = parent->constraints->index(t);
                    ctx.constraints->outerIndices[i] = PackedConstraintNode(parent->constraints, outer);
                    outerList = outer;
                } else {
                    types->constraintNodes[t.index] = ctx.constraints->outerIndices[i];
                    assert(types->constraintNodes[t.index].depth() == parent->constraints->depth);
                    outerList = types->constraintNodes[t.index].index();
                }
                if (ctx.constraints->constraints[i].hasRefinementList) {
                    auto& refinements = parent->constraints->constraints[outerList].ensureRefinementList(*parent->constraints);
                    refinements.append(ctx.constraints->constraints[i].refinementList(*ctx.constraints));
                }
                for (Constraint constraint : ctx.constraints->constraints[i]) {
                    ConstraintIndex i = constraint.index;
                    Type ct = expand(types->get(ctx.constraints->constrainedTypes[i]));
                    if (t.index == ct.index)
                        continue;
                    if (tConcrete && ct.isConcrete())
                        continue;
                    ConstraintIndex outerIndex;
                    if (ctx.constraints->outerIndices[i].index() == InvalidConstraint || ctx.constraints->outerIndices[i].depth() != parent->constraints->depth) {
                        types->constraintNodes[ct.index] = {};
                        outerIndex = parent->constraints->index(ct);
                        ctx.constraints->outerIndices[i] = PackedConstraintNode(parent->constraints, outerIndex);
                    } else {
                        outerIndex = (types->constraintNodes[ct.index] = ctx.constraints->outerIndices[i]).index();
                        assert(types->constraintNodes[ct.index].depth() == parent->constraints->depth);
                    }
                    parent->constraints->constraints[outerList].add(Constraint { outerIndex, constraint.kind });
                    if (constraint.kind == Constraint::Order)
                        parent->constraints->constraints[outerList].setNeedsRefinement();
                    if UNLIKELY(config::verboseUnify >= 3)
                        println("[TYPE]\t - Added constraint ", ct, constraint.kind == Constraint::Subtype ? " <: " : " =: ", t, " to parent constraint graph.");
                }
            }
            for (auto [i, t] : enumerate(ctx.constraints->constrainedTypes)) if (!nonForwarded[i])
                types->constraintNodes[t] = ctx.constraints->outerIndices[i];
        } else {
            // If we're the top-level inference context, then we need to wrap
            // up. This means we drain the remaining order of types,
            // concretifying any variables that have concrete bounds, until
            // there are none left.

            while (order.size()) {
                bool madeProgress = false;
                order.removeIf([&](ConstraintIndex i) {
                    bool shouldRemove = false;
                    Type origType = constraints.types->get(constraints.constrainedTypes[i]);
                    Type type = origType;
                    if (expand(type).isVar()) {
                        if (expand(type.asVar().lowerBound()).isConcrete() && expand(type.asVar().upperBound()).isConcrete()) {
                            type.concretify();
                            shouldRemove = true;
                            madeProgress = true;
                        }
                    } else if (expand(type).isConcrete())
                        shouldRemove = true;

                    for (Constraint constraint : constraints.constraints[i])
                        processSubtypeConstraint(type, constraint);

                    if (constraints.constraints[i].doesNeedRefinement()) {
                        assert(origType.isVar());
                        assert(origType.asVar().hasOwner());

                        AST ast = origType.asVar().owner();
                        assert(!ast.isLeaf());
                        switch (refine(ctx, ast.function(), ast, type)) {
                            case RefineSuccess:
                                break;
                            case RefineFailure:
                            case NotEnoughInformation:
                                type_error("Couldn't refine node ", ast, " after inferring type ", type);
                        }
                    }

                    if UNLIKELY(constraints.constraints[i].hasRefinementList) {
                        auto& list = constraints.constraints[i].refinementList(constraints);
                        for (ConstraintIndex i : list) {
                            Type origType = constraints.types->get(constraints.constrainedTypes[i]);
                            assert(origType.isVar());
                            assert(origType.asVar().hasOwner());
                            AST ast = origType.asVar().owner();
                            assert(!ast.isLeaf());
                            switch (refine(ctx, ast.function(), ast, type)) {
                                case RefineSuccess:
                                    break;
                                case RefineFailure:
                                case NotEnoughInformation:
                                    type_error("Couldn't refine node ", ast, " after inferring type ", type);
                                    break;
                            }
                        }
                        constraints.constraints[i].dropRefinementList(constraints);
                    }

                    return shouldRemove;
                });
                if (!madeProgress) {
                    // If we ever stop being able to make progress, we just concretify everything.
                    for (ConstraintIndex i : order) {
                        Type type = constraints.types->get(constraints.constrainedTypes[i]);
                        type.concretify();
                        for (Constraint constraint : constraints.constraints[i])
                            processSubtypeConstraint(type, constraint);
                    }
                    order.clear();
                }
            }
        }
    }

    void checkConstruct(InferenceContext& ctx, Function* function, AST ast) {
        assert(ast.kind() == ASTKind::Construct);
        Type type = ast.type();
        Module* module = ast.module;
        switch (type.kind()) {
            case TypeKind::Primitive:
                if (type != Char)
                    break;
                fallthrough;
            case TypeKind::Numeric: {
                // Any Char or number can be cast to any other Char or number.
                Type operandType = inferredType(ctx, function, ast.child(1));
                type_assert(operandType.unifyOnto(module->charType(), nullptr, Query) == UnifySuccess
                    || operandType.unifyOnto(module->topNumberType(), nullptr, Query) == UnifySuccess);
                break;
            }
            case TypeKind::Pointer: {
                Type operandType = inferredType(ctx, function, ast.child(1));
                type_assert(operandType.isPtr());
                break;
            }
            case TypeKind::Slice: {
                Type operandType = inferredType(ctx, function, ast.child(1));
                type_assert(operandType.isSlice());
                break;
            }
            default:
                break;
        }
    }

    void check(InferenceContext& ctx, Function* function, AST ast) {
        Module* module = ast.module;
        TypeSystem* types = module->types;
        Type lhsType, rhsType, operandType, resultType;

        switch (ast.kind()) {
            case ASTKind::Call:
                if (ast.child(0).kind() == ASTKind::ResolvedFunction && ast.child(0).resolvedFunction()->intrinsic) {
                    Intrinsic intrinsic = ast.child(0).resolvedFunction()->intrinsic;
                    vec<ASTWord> params;
                    vec<TypeIndex> types;
                    for (u32 i = 1; i < ast.arity(); i ++) {
                        ASTWord word;
                        if (ast.child(i).isLeaf())
                            word = ast.child(i).word;
                        else
                            word.makeRef(ast.child(i).node);
                        params.push(word);
                        Type paramType = concreteType(module, inferredType(ctx, function, ast.child(i)));
                        types.push(paramType.index);
                    }
                    AST intrinsicNode = intrinsic.transform(module, ast.origin(), ast.scope(), params, concreteType(module, ast.type()).index, types);
                    if (intrinsicNode.isLeaf())
                        intrinsicNode = module->add(ASTKind::Paren, ast.origin(), ast.scope(), inferredType(ctx, function, intrinsicNode), intrinsicNode);
                    unifyInPlace(intrinsicNode.type(), ast);
                    module->replace(ast, intrinsicNode);
                }
                break;

            case ASTKind::Less:
            case ASTKind::LessEq:
            case ASTKind::Greater:
            case ASTKind::GreaterEq:
            case ASTKind::Equal:
            case ASTKind::NotEqual:
                lhsType = inferredType(ctx, function, ast.child(0));
                rhsType = inferredType(ctx, function, ast.child(1));
                operandType = concreteType(module, pickTypeFromEqualPair(lhsType, rhsType));
                if (ast.kind() == ASTKind::Equal || ast.kind() == ASTKind::NotEqual)
                    type_assert(operandType.isNum()
                        || operandType.isFunc()
                        || isAtomOnly(operandType)
                        || operandType == Bool
                        || operandType == Char
                        || operandType.isPtr());
                else
                    type_assert(operandType.isNum() || operandType == Char);
                break;

            case ASTKind::Construct:
                checkConstruct(ctx, function, ast);
                break;

            case ASTKind::TopLevel:
                concretifyNode(ast);
                break;

            case ASTKind::GetField:
            case ASTKind::SetField:
            case ASTKind::AddrField:
            case ASTKind::EnsureAddrField:
                if (isIdentifier(ast.child(1)))
                    refine(ctx, function, ast, ast.type());
                break;

            default:
                break;
        }
    }

    void evaluateConstants(Module* module, Function* function) {
        Value env = createEnv(module, function);
        evaluateConstantDecls(module, function, env);
        finalizeConstants(module, function, env);

        const auto& defs = function ? function->locals : module->globals;
        for (const auto& info : defs) if (info.kind == VariableKind::Function && !info.isImport) {
            AST decl = module->node(info.decl);
            evaluateConstants(module, decl.function());
        }

        for (NodeIndex node : (function ? function->typesThatNeedConst : module->typesThatNeedConst)) {
            AST ast = module->node(node);
            switch (ast.kind()) {
                case ASTKind::ArrayType: {
                    auto value = eval(env, ast.child(1));
                    u64 size;
                    if (value.kind() == Value::Unsigned)
                        size = value.u;
                    else if (value.kind() == Value::Int)
                        size = value.i;
                    else {
                        ast.type().asVar().makeEqual(module->voidType());
                        error(module, ast.childOrigin(1), "Couldn't evaluate array size expression '", snippet(ast, 1), "' to an integer.");
                        continue;
                    }
                    if (size == 0)
                        error(module, ast.childOrigin(1), "Array type dimension must be greater than zero.");
                    else if (size >= 0x100000000ull)
                        error(module, ast.childOrigin(1), "Array type dimension must be a positive 32-bit integer.");
                    ast.type().asVar().makeEqual(module->arrayType(evaluateType(module, function, ast.child(0)), size));
                    ast.setType(expand(ast.type()));
                    break;
                }
                default:
                    break;
            }
        }
    }

    void finalizeInstantiatedFunction(InferenceContext& ctx, Module* callerModule, Function* function) {
        assert(function->isInstantiation);
        Module* module = function->generic->module;
        Function* generic = function->generic;
        Type type = function->type();
        auto funcType = type.asFunc();
        AST decl = module->node(function->decl);
        AST genericDecl = module->node(generic->decl);

        // Now we create a different key. This will contain the concrete
        // types of our final signature, as well as the list of resolved
        // function indices in the instantiated body. By incorporating the
        // list of resolved functions, we can look across scope/module
        // boundaries to see if a structurally identical instantiation already
        // exists.
        funcType.concretify();
        auto concreteSignature = funcType.cloneExpand().asFunc();
        vec<u32> functionIndices;
        gatherResolvedFunctions(functionIndices, function, { decl, 4 });

        auto concreteKey = SignatureKey::create(concreteSignature.parameterCount(), functionIndices.size());
        concreteKey.setReturnType(packedBoundsFor(concreteSignature.returnType()));
        for (u32 i = 0; i < concreteSignature.parameterCount(); i ++)
            concreteKey.setParameterType(i, packedBoundsFor(concreteSignature.parameterType(i)));
        concreteKey.setResolutions(functionIndices);
        concreteKey.computeHash();

        auto it = generic->instantiations->find(concreteKey);
        if (it != generic->instantiations->end()) {
            // Not only is there an existing instantiation, but we need to fix
            // the cache for our non-concrete parameters to point to the
            // existing instantiation too.

            if UNLIKELY(config::verboseInstantiation)
                println("[TYPE]\tInstantiated ", generic, "/", function->globalIndex, " with signature ", SignatureKeyLogger { module->types, function->initialKey }, " and concrete signature ", SignatureKeyLogger { module->types, concreteKey }, ", which matches existing version with signature ", it->value->type());

            auto existing = it->value;
            generic->instantiations->put(function->initialKey, existing);

            // We also create a scoped key with our concrete parameters, in
            // case we run into an instantiation where we know our signature
            // concretely in this scope.
            function->initialKey.setReturnType(packedBoundsFor(concreteSignature.returnType()));
            for (u32 i = 0; i < concreteSignature.parameterCount(); i ++)
                function->initialKey.setParameterType(i, packedBoundsFor(concreteSignature.parameterType(i)));
            function->initialKey.computeHash();
            generic->instantiations->put(function->initialKey, existing);
            function->forward = existing;
            return;
        }

        // Otherwise, we are truly the first instantiation with this signature,
        // so we become the canonical copy and insert ourselves into the map.
        generic->instantiations->put(concreteKey, function);
        generic->module->instantiationsToGenerate.insert(function);

        if UNLIKELY(config::printInferredTree && generic->module != callerModule)
            println(Multiline(decl), '\n');

        if UNLIKELY(config::verboseInstantiation)
            println("[TYPE]\tInstantiated ", generic, "/", function->globalIndex, " with signature ", SignatureKeyLogger { module->types, function->initialKey }, " and unique concrete signature ", SignatureKeyLogger { module->types, concreteKey });

        // And we set up entries with the scoped keys too.
        generic->instantiations->put(function->initialKey, function);
        function->initialKey.setReturnType(packedBoundsFor(concreteSignature.returnType()));
        for (u32 i = 0; i < concreteSignature.parameterCount(); i ++)
            function->initialKey.setParameterType(i, packedBoundsFor(concreteSignature.parameterType(i)));
        function->initialKey.computeHash();
        generic->instantiations->put(function->initialKey, function);

        if (function->captures.size())
            ctx.closuresToFinalize->push(function);

        if (genericDecl.child(1).missing())
            genericDecl.setChild(1, decl);
        else
            genericDecl.setChild(1, module->add(ASTKind::Then, genericDecl.origin(), genericDecl.scope(), module->voidType(), genericDecl.child(1), decl));
    }

    void finalizeClosureRecord(Module* module, Function* closureFunction) {
        // for (u32 i = 0; i < closureFunction->captures.size(); i ++) if (closureFunction->captureByRef[i]) {
        //     auto type = module->type(closureFunction->captureTypes[i]);
        //     closureFunction->captureTypes[i] = module->ptrType(type).index;
        // }
    }

    NOINLINE Artifact* inferAndCheckTypes(Artifact* artifact) {
        assert(artifact->kind == ArtifactKind::ResolvedAST);

        Module* module = artifact->as<Module>();
        module->nodeTypes.expandTo(module->ast.size(), InvalidType);

        // First, initialize all constant variable declarations.

        evaluateConstants(module, nullptr);

        // Next, discover type and ordering constraints.

        Constraints constraints(module, module->types, 0);
        vec<AST, 16> lateChecks;
        vec<TypeIndex, 16> lateResolves;
        vec<Function*, 16> instantiatedFunctions;
        vec<Function*> closuresToFinalize;

        InferenceContext globalCtx;
        globalCtx.constraints = &constraints;
        globalCtx.lateChecks = &lateChecks;
        globalCtx.lateResolves = &lateResolves;
        globalCtx.instantiatedFunctions = &instantiatedFunctions;
        globalCtx.closuresToFinalize = &closuresToFinalize;
        globalCtx.currentInstantiation = nullptr;
        globalCtx.parent = nullptr;

        Evaluation inference = infer(globalCtx, nullptr, module->getTopLevel());
        if UNLIKELY(config::printTypeConstraintsAsDOT) {
            fd dotfile = file::stdout;
            if (config::cloverDOTFile.size())
                dotfile = file::openbuf(config::cloverDOTFile, file::WRITE | file::APPEND);
            writeln(dotfile, DOT(constraints));
            if (dotfile != file::stdout)
                file::closebuf(dotfile);
        }
        if UNLIKELY(config::printTypeConstraints)
            printTypeConstraints(module->types, &constraints);
        if UNLIKELY(config::printInferredTreeAfterEachPass) {
            println("| Module after type discovery pass: ");
            println("*-----------------------------------");
            module->print(module->compilation), println();
        }

        refineGraph(module, globalCtx, nullptr);
        if UNLIKELY(config::printInferredTreeAfterEachPass) {
            println("| Module after type refinement pass: ");
            println("*------------------------------------");
            module->print(module->compilation), println();
        }

        for (TypeIndex v : *globalCtx.lateResolves)
            expand(module->type(v)).concretify();
        for (AST ast : *globalCtx.lateChecks) {
            assert(!ast.isLeaf());
            ast = ast.module->node(ast.node); // Needed because we may have replaced the node since reporting this check.
            check(globalCtx, ast.function(), ast);
        }
        globalCtx.lateChecks->clear();
        globalCtx.lateResolves->clear();

        for (Function* function : *globalCtx.instantiatedFunctions)
            finalizeInstantiatedFunction(globalCtx, module, function);

        if UNLIKELY(config::printInferredTreeAfterEachPass) {
            println("| Module after type checking pass: ");
            println("*----------------------------------");
            module->print(module->compilation), println();
        }

        for (Function* function : *globalCtx.closuresToFinalize)
            finalizeClosureRecord(module, function);

        if UNLIKELY(config::printInferredTree)
            module->print(module->compilation), println();

        globalCtx.constraints->clear();
        artifact->update(ArtifactKind::CheckedAST, module);
        return artifact;
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const DOT<Constraints>& dot) {
        const auto& constraints = dot.value;

        io = format(io, "digraph G {\n");
        bitset<128> visited;
        for (u32 i = 0; i < constraints.constraints.size(); i ++) {
            u32 index = i;
            if (constraints.constraints[index].isForwarded())
                index = constraints.constraints[index].expand();
            if (visited[index])
                continue;
            visited.on(index);
            Type type = constraints.types->get(constraints.constrainedTypes[index]);
            const auto& node = constraints.constraints[index];
            io = format(io, "    node_", index, " [label=\"", type);
            if (type.isVar())
                io = format(io, " {", type.asVar().lowerBound(), ":", type.asVar().upperBound(), "}");
            io = format(io, "\"]\n");
            for (u32 j = 0; j < node.size(); j ++) {
                if (node[j].kind == Constraint::Order) {
                    io = format(io, "    node_", node[j].index, " -> node_", index);
                    io = format(io, " [color=red]");
                } else if (node[j].kind == Constraint::Substitute) {
                    io = format(io, "    node_", node[j].index, " -> node_", index);
                    io = format(io, " [color=blue]");
                } else
                    io = format(io, "    node_", index, " -> node_", node[j].index);
                io = format(io, "\n");
            }
        }
        return format(io, "}\n");
    }
}