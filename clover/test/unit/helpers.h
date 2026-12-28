#include "clover/compilation.h"
#include "clover/load.h"
#include "clover/lex.h"
#include "clover/parse.h"
#include "clover/resolve.h"
#include "clover/typecheck.h"
#include "clover/analyze.h"
#include "clover/gen.h"
#include "util/test/harness.h"

using namespace clover;

struct OwnedArtifact {
    Artifact* artifact;

    inline OwnedArtifact(Artifact* artifact_in):
        artifact(artifact_in) {}

    inline ~OwnedArtifact() {
        if (artifact)
            delete artifact->parent->compilation;
    }

    inline OwnedArtifact(OwnedArtifact&& other):
        artifact(other.artifact) {
        other.artifact = nullptr;
    }

    OwnedArtifact& operator=(OwnedArtifact&& other) = delete;

    PREVENT_COPYING(OwnedArtifact);

    template<typename T>
    inline T* as() {
        return artifact->as<T>();
    }

    template<typename T>
    inline const T* as() const {
        return artifact->as<T>();
    }
};

enum ShouldComparePos { ComparePos, IgnorePos };
bool sameAST(ArtifactKind, Function*, AST a, AST b, ShouldComparePos posMode);

inline bool sameAST(OwnedArtifact&& a, OwnedArtifact&& b, ShouldComparePos posMode) {
    return sameAST(a.artifact->kind, nullptr, a.as<Module>()->getTopLevel(), b.as<Module>()->getTopLevel(), posMode);
}

#define SYM(s) artifact.artifact->parent->compilation->sym(s)
#define STR(s) artifact.artifact->parent->compilation->str(s)

extern bool inExpectErrorsScope;

struct ExpectErrorsScope {
    bool reportImmediately, inExpectErrors;

    inline ExpectErrorsScope() {
        inExpectErrors = inExpectErrorsScope;
        reportImmediately = config::reportErrorsImmediately;

        config::reportErrorsImmediately = false;
        inExpectErrorsScope = true;
    }

    inline ~ExpectErrorsScope() {
        config::reportErrorsImmediately = reportImmediately;
        inExpectErrorsScope = inExpectErrors;
    }
};

#define EXPECT_ERRORS ExpectErrorsScope _errorsScope

#define ASSERT_DID_ERROR(instance) do { ASSERT(instance.artifact->hasErrors()); if UNLIKELY(config::reportExpectedTestErrors) reportErrors(instance.artifact); } while (false)
#define ASSERT_NO_ERRORS(instance) do { if (instance.artifact->hasErrors()) { reportErrors(instance.artifact); ASSERT(false); return; } } while (false)
#define ASSERT_NO_ERRORS_ARTIFACT(artifact) [&] { if (!inExpectErrorsScope) { if (artifact->hasErrors()) { reportErrors(artifact); ASSERT(false); } } } ()

template<typename Ret, typename... Args>
struct clfunc {
    Ret(*fptr)(Args..., void*);
    void* closure;

    Ret operator()(Args... args) {
        return fptr(args..., closure);
    }
};

#define LEX(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define PARSE_SEXP(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = parseAsSexp(source); \
        return source; \
    }())

#define PARSE(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define PARSE_EXPAND(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define SCOPE(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::computeScopes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define RESOLVE(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::computeScopes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::resolveNamesAndTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define TYPECHECK(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::computeScopes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::resolveNamesAndTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::inferAndCheckTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define ANALYZE(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::computeScopes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::resolveNamesAndTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::inferAndCheckTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::analyze(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        return source; \
    }())

#define COMPILE(str) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        JITRuntimeShims shims(compilation->symbols); \
        Artifact* source = addSourceString(compilation, cstring("test"), cstring(str)); \
        source = lex(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::parse(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::computeScopes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::resolveNamesAndTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source = clover::inferAndCheckTypes(source); \
        ASSERT_NO_ERRORS_ARTIFACT(source); \
        source->update(ArtifactKind::FinalizedAST, source->as<Module>()); \
        source = clover::generateJasmine(source, config::forceOptLevel == -1 ? 0 : config::forceOptLevel); \
        if (source->kind != ArtifactKind::Assembly) \
            source = clover::emitAssembly(source, config::forceOptLevel == -1 ? 0 : config::forceOptLevel); \
        return source; \
    }())

template<typename T>
T* lookup(const i8* name, JasmineExecutable exec) {
    void* ptr = jasmine_lookup_symbol(exec, name, findc(name, 0));
    return (T*)ptr;
}

#define FOR_EACH_INT(macro, ...) \
    macro(I8, i8, __VA_ARGS__) \
    macro(I16, i16, __VA_ARGS__) \
    macro(I32, i32, __VA_ARGS__) \
    macro(I64, i64, __VA_ARGS__)

#define FOR_EACH_UINT(macro, ...) \
    macro(U8, u8, __VA_ARGS__) \
    macro(U16, u16, __VA_ARGS__) \
    macro(U32, u32, __VA_ARGS__) \
    macro(U64, u64, __VA_ARGS__)

#define FOR_EACH_FLOAT(macro, ...) \
    macro(F32, f32, __VA_ARGS__) \
    macro(F64, f64, __VA_ARGS__)

#define FOR_EACH_NUMBER(macro, ...) \
    FOR_EACH_INT(macro, __VA_ARGS__) \
    FOR_EACH_UINT(macro, __VA_ARGS__) \
    FOR_EACH_FLOAT(macro, __VA_ARGS__)

constexpr f64 EPSILON = 0.00001;

struct Substitutions {
    map<const_slice<i8>, const_slice<i8>> substitutions;

    bool isdelim(i8 ch) {
        return ch == ' ' || ch == '\t' || ch == '\n' || ch == ',' || ch == ':' || ch == '(' || ch == ')'
            || ch == '{' || ch == '}' || ch == '[' || ch == ']' || ch == '.' || ch == '*';
    }

    const_slice<i8> substitute(const_slice<i8> src) {
        i32 i = 0;
        vec<i8> result;
        i8 buffer[64];
        while (i < src.size()) {
            if (src[i] == '$') {
                i ++;
                u32 j = 0;
                while (i < src.size() && !isdelim(src[i]))
                    buffer[j ++] = src[i ++];
                auto it = substitutions.find({ buffer, iword(j) });
                assert(it != substitutions.end());
                for (u32 j = 0; j < it->value.size(); j ++)
                    result.push(it->value[j]);
                continue;
            }
            result.push(src[i ++]);
        }
        // println("Substituted ", src, " into ", result);
        return result.take_slice();
    }
};

#define COMPILE_SUBST(src) \
    OwnedArtifact([&]() -> Artifact* { \
        Compilation* compilation = new Compilation(); \
        Artifact* source = addSourceString(compilation, cstring("test"), substitutions.substitute(cstring(src))); \
        source = lex(source); \
        source = clover::parse(source); \
        source = clover::computeScopes(source); \
        source = clover::resolveNamesAndTypes(source); \
        source = clover::inferAndCheckTypes(source); \
        source->update(ArtifactKind::FinalizedAST, source->as<Module>()); \
        source->as<Module>()->noMangling = true; \
        source = clover::generateJasmine(source, config::forceOptLevel == -1 ? 0 : config::forceOptLevel); \
        if (source->kind != ArtifactKind::Assembly) \
            source = clover::emitAssembly(source, config::forceOptLevel == -1 ? 0 : config::forceOptLevel); \
        return source; \
    }())

#define DEFINE_CODEGEN_TEST(type_upper, type_lower, name, ...) \
    TEST(name ## _ ## type_lower) { \
        using type = type_lower; \
        Substitutions substitutions; \
        substitutions.substitutions.put(cstring("T"), cstring(#type_lower)); \
        __VA_ARGS__ \
    }
