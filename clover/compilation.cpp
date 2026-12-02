#include "clover/compilation.h"
#include "clover/scope.h"
#include "clover/resolve.h"
#include "clover/typecheck.h"
#include "clover/type.h"
#include "clover/analyze.h"
#include "clover/error.h"
#include "clover/lex.h"
#include "clover/parse.h"
#include "clover/gen.h"
#include "util/config.h"

namespace clover {
    const i8* ArtifactKindNames[(u32)ArtifactKind::NumArtifactKinds] = {
        #define CREATE_STRING(name) #name,
        FOR_EACH_ARTIFACT_KIND(CREATE_STRING)
        #undef CREATE_STRING
    };

    ArtifactData::~ArtifactData() {}

    void Directory::addArtifact(Symbol name, Artifact* artifact) {
        auto it = mapping.find(name);
        if (it != mapping.end()) {
            if (it->value < 0)
                panic("Resource '", compilation->str(name), "' is a directory!");
            return;
        }
        mapping.put(name, artifactList.size());
        artifactList.push(artifact);
        compilation->filesChanged = true;
    }

    void Directory::addSubDirectory(Symbol name, Directory* directory) {
        auto it = mapping.find(name);
        if (it != mapping.end()) {
            if (it->value >= 0)
                panic("Resource '", compilation->str(name), "' is not a directory!");
            return;
        }
        mapping.put(name, -i32(directoryList.size() + 1));
        directoryList.push(directory);
        compilation->filesChanged = true;
    }

    Artifact* Directory::artifactByName(Symbol name) {
        auto it = mapping.find(name);
        if UNLIKELY(it == mapping.end())
            return nullptr;
        assert(it->value >= 0);
        return artifactList[it->value];
    }

    Directory* Directory::directoryByName(Symbol name) {
        auto it = mapping.find(name);
        if UNLIKELY(it == mapping.end())
            return nullptr;
        assert(it->value < 0);
        return directoryList[-it->value - 1];
    }

    Directory* Directory::ensureDirectoryByName(Symbol name) {
        auto it = mapping.find(name);
        if UNLIKELY(it == mapping.end()) {
            auto newDirectory = new Directory(compilation, this, name);
            addSubDirectory(name, newDirectory);
            return newDirectory;
        }
        assert(it->value < 0);
        return directoryList[-it->value - 1];
    }

    void Artifact::print() {
        Compilation* compilation = parent->compilation;
        ::print("=== Artifact ");
        Directory* directory = parent;
        vec<Symbol, 16> path;
        while (directory != compilation->root)
            path.push(directory->name), directory = directory->parent;
        for (i64 i = i64(path.size()) - 1; i >= 0; i --)
            ::print(compilation->str(path[i]), '.');
        ::println(compilation->str(name), ": ", ArtifactKindNames[(u32)kind], " (", data->reportSize(), " bytes) ===");
        data->print(compilation);
        ::println();
    }

    u32 ArtifactData::errorCount() const {
        return numErrors;
    }

    void printDirectoryName(Directory* directory) {
        if (directory->parent) {
            printDirectoryName(directory->parent);
            print('/', directory->compilation->str(directory->name));
        }
    }

    bool printRelativeDirectoryName(Directory* directory) {
        if (directory == directory->compilation->cwd)
            return false;
        bool printedAnything = false;
        if (directory->parent) {
            printRelativeDirectoryName(directory->parent);
            if (directory->parent != directory->compilation->cwd)
                print('/');
            print(directory->compilation->str(directory->name));
            printedAnything = true;
        }
        return printedAnything;
    }

    void printArtifactName(Artifact* artifact) {
        Compilation* compilation = artifact->parent->compilation;
        if (printRelativeDirectoryName(artifact->parent))
            print('/');
        if (artifact->filename.size())
            print(artifact->filename);
        else
            print(compilation->str(artifact->name));
    }

    void ArtifactData::addError(Error* error) {
        error->next = errors;
        errors = error;
        if (++ numErrors >= 20) {
            reportErrors(this);
            ::print("[");
            printArtifactName(error->module->artifact);
            ::println(":-] " BOLDRED "error" RESET ": Too many errors reported; exiting now.");
            process::exit(1);
        }
    }

    void ArtifactData::takeErrors(vec<Error*>& collector) {
        while (errors) {
            Error* node = errors;
            errors = node->next;
            node->next = nullptr;
            collector.push(node);
        }
    }

    void ArtifactData::clearErrors() {
        while (errors) {
            Error* node = errors;
            errors = node->next;
            delete node;
        }
        numErrors = 0;
    }

    Compilation::Compilation() {
        #define DEFINE_SYMBOL(name, value) sym(value);
        FOR_EACH_RESERVED_SYMBOL(DEFINE_SYMBOL)
        #undef DEFINE_SYMBOL

        #define ASSERT_SYMBOL(name, value) assert(sym(value) == (u32)ReservedSymbols::name);
        FOR_EACH_RESERVED_SYMBOL(ASSERT_SYMBOL)
        #undef ASSERT_SYMBOL

        root = new Directory(this, nullptr, sym(""));
        vec<u32> fakeOffsets;
        rootModule = new Module(this, nullptr, cstring(""), move(fakeOffsets));
        rootScope = nullptr;
        types = new TypeSystem(this);
        slice<i8> buf = { new i8[256], 256 };

        array<i8, 4096> cwdbuf;
        cwdPath = file::cwd(cwdbuf).dup();
        auto path = Path(cwdPath);
        auto* dir = root;
        for (const auto& s : path.segments) {
            assert(this == dir->compilation);
            dir = dir->ensureDirectoryByName(sym(s));
        }
        cwd = dir;
        searchDirectories.push(cwd);
    }

    Compilation::~Compilation() {
        delete root;
        delete types;
        delete[] cwdPath.data();
        if (shims) delete shims;
    }

    JITRuntimeShims* Compilation::ensureJITRuntimeShims() {
        if (!shims) {
            shims = new JITRuntimeShims(symbols);
            initializeJITRuntime(*shims);
        }
        return shims;
    }

    void toposortArtifacts(Compilation* compilation, Artifact* artifact, vec<Artifact*>& order) {
        if (artifact->mark & 1)
            return;
        if (artifact->mark & 2)
            unreachable("Cyclic local import detected.");

        artifact->mark |= 2; // Give temporary mark.
        for (Artifact* import : artifact->imports) {
            if (import->mark & 1)
                continue; // Has permanent mark.
            toposortArtifacts(compilation, import, order);
        }
        artifact->mark |= 1; // Give permanent mark.
        order.push(artifact);
    }

    void Compilation::ensureTopologicalOrder() {
        if (topologicalOrder.size())
            return;
        auto& topologicalOrder = this->topologicalOrder;
        forEachArtifact([&](Artifact* artifact) {
            if (!(artifact->mark & 1))
                toposortArtifacts(this, artifact, topologicalOrder);
        });
    }

    void Compilation::addSearchDirectory(const_slice<i8> relpath) {
        if UNLIKELY(config::verboseSearchDirectories)
            println("[FILE]\tAdded search directory ", cwdPath, "/", relpath);
        Path path = cwdPath;
        u32 cwdSize = path.segments.size();
        path.append(relpath);
        Directory* dir = cwd;
        for (u32 i = cwdSize; i < path.segments.size(); i ++)
            dir = dir->ensureDirectoryByName(sym(path.segments[i]));
        assert(dir != cwd);
        searchDirectories.push(dir);
    }

    void printSourceLine(ArtifactData* data, maybe<Pos> start, maybe<Pos> end) {
        if (!start || !end)
            return;
        auto src = data->getSource();
        auto lines = data->getLineOffsets();
        if (src && lines) {
            const_slice<i8> line;
            if (start->line == lines->size() - 1)
                line = src->drop(lines->last());
            else {
                u32 firstOffset = (*lines)[start->line];
                u32 lastOffset = (*lines)[start->line + 1];
                line = (*src)[{ firstOffset, lastOffset }];
            }
            print("    ", line);
            if (line.last() != '\n')
                println();
            for (u32 i = 0; i < start->column + 4; i ++)
                print(' ');
            for (u32 i = start->column + 4; i < (end->line > start->line ? line.size() + 3 : end->column + 4); i ++)
                print('^');
            println();
        }
    }

    pair<maybe<Pos>, maybe<Pos>> extractPositions(Note* note) {
        maybe<Pos> start, end;
        if (!note->isPos) {
            Module* module = (Module*)note->module;
            IndexPair<u32, u32> bounds;
            if (note->isNode) {
                AST node = module->node(note->node);
                if (note->child != -1)
                    bounds = node.childOrigin(note->child);
                else
                    bounds = node.origin();
            } else
                bounds = note->origin;
            auto tokens = module->ensureTokens();
            if (bounds.first < tokens.size()) {
                Pos pos = tokens[bounds.first].pos;
                if (tokens[bounds.first].token == WhitespaceIndent)
                    pos.column -= 4;
                start = some<Pos>(pos);
            }
            if (bounds.second < tokens.size()) {
                Pos pos = tokens[bounds.second].pos;
                if (tokens[bounds.second].token != WhitespaceNewline && tokens[bounds.second].token != WhitespaceIndent)
                    pos.column += module->str(tokens[bounds.second].token).size();
                end = some<Pos>(pos);
            }
        } else
            start = end = some<Pos>(note->pos);
        return { start, end };
    }

    void reportNote(Artifact* artifact, Note* note) {
        print("[");
        printArtifactName(note->module->artifact);
        const auto& [start, end] = extractPositions(note);
        if (start)
            print(":", start->line + 1);
        else
            print(":-");
        println("] " BOLDGRAY "note" RESET ": ", note->message);
        printSourceLine(note->module, start, end);
    }

    void reportNote(ArtifactData* data, Note* note) {
        print("[<unknown>");
        const auto& [start, end] = extractPositions(note);
        if (start)
            print(":", start->line + 1);
        else
            print(":-");
        println("] " BOLDGRAY "note" RESET ": ", note->message);
        printSourceLine(note->module, start, end);
    }

    void reportError(Artifact* artifact, Error* error) {
        print("[");
        printArtifactName(error->module->artifact);
        const auto& [start, end] = extractPositions(error);
        if (start)
            print(":", start->line + 1);
        else
            print(":-");
        println("] " BOLDRED "error" RESET ": ", error->message);
        printSourceLine(error->module, start, end);

        for (Note* note : error->notes)
            reportNote(artifact, note);
    }

    void reportError(ArtifactData* data, Error* error) {
        print("[<unknown>");
        const auto& [start, end] = extractPositions(error);
        if (start)
            print(":", start->line + 1);
        else
            print(":-");
        println("] " BOLDRED "error" RESET ": ", error->message);
        printSourceLine(error->module, start, end);

        for (Note* note : error->notes)
            reportNote(data, note);
    }

    void reportErrorsAndExit(Artifact* artifact) {
        reportErrors(artifact);
        process::exit(1);
    }

    void reportErrorsAndExit(ArtifactData* data) {
        reportErrors(data);
        process::exit(1);
    }

    void reportErrors(Artifact* artifact) {
        vec<Error*> errors;
        artifact->takeErrors(errors);

        for (Error* error : reversed(errors))
            reportError(artifact, error);
    }

    void reportErrors(ArtifactData* data) {
        vec<Error*> errors;
        data->takeErrors(errors);

        for (Error* error : reversed(errors))
            reportError(data, error);
    }

    Artifact* compileUntil(Compilation* compilation, ArtifactKind target, Artifact* artifact) {
        if (artifact->kind == target)
            return artifact;
        switch (target) {
            case ArtifactKind::Source:
                return artifact;
            case ArtifactKind::Tokens:
                artifact = lex(artifact);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::ParsedAST:
                artifact = compileUntil(compilation, ArtifactKind::Tokens, artifact);
                if UNLIKELY(config::parseAsSexp)
                    artifact = clover::parseAsSexp(artifact);
                else
                    artifact = clover::parse(artifact);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::ScopedAST:
                artifact = compileUntil(compilation, ArtifactKind::ParsedAST, artifact);
                artifact = clover::computeScopes(artifact);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::ResolvedAST:
                artifact = compileUntil(compilation, ArtifactKind::ScopedAST, artifact);
                artifact = clover::resolveNamesAndTypes(artifact);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::CheckedAST:
                artifact = compileUntil(compilation, ArtifactKind::ResolvedAST, artifact);
                artifact = clover::inferAndCheckTypes(artifact);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::AnalyzedAST:
                artifact = compileUntil(compilation, ArtifactKind::CheckedAST, artifact);
                artifact = clover::analyze(artifact);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::FinalizedAST:
                artifact = compileUntil(compilation, config::finalizeAfterTypechecking ? ArtifactKind::CheckedAST : ArtifactKind::AnalyzedAST, artifact);
                artifact->update(ArtifactKind::FinalizedAST, artifact->as<Module>());
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::JasmineIR:
                artifact = compileUntil(compilation, ArtifactKind::FinalizedAST, artifact);
                artifact = generateJasmine(artifact, compilation->optimizationLevel);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            case ArtifactKind::Assembly:
                artifact = compileUntil(compilation, ArtifactKind::JasmineIR, artifact);
                if (artifact->kind == ArtifactKind::Assembly)
                    return artifact;
                artifact = emitAssembly(artifact, compilation->optimizationLevel);
                if (artifact->hasErrors())
                    reportErrorsAndExit(artifact);
                return artifact;
            default:
                unreachable("Unimplemented compilation stage ", target);
        }
    }

    void compileUntil(Compilation* compilation, ArtifactKind target) {
        do {
            compilation->filesChanged = false;
            compilation->forEachArtifact([&](Artifact*& artifact) {
                artifact = compileUntil(compilation, target, artifact);
            });
        } while (compilation->filesChanged);
    }

    void compile(Compilation* compilation) {
        ArtifactKind defaultTarget = ArtifactKind::Assembly;
        if UNLIKELY(config::loadOnly)
            defaultTarget = ArtifactKind::Source;
        if UNLIKELY(config::lexOnly)
            defaultTarget = ArtifactKind::Tokens;
        if UNLIKELY(config::parseOnly)
            defaultTarget = ArtifactKind::ParsedAST;
        if UNLIKELY(config::typecheckOnly)
            defaultTarget = ArtifactKind::CheckedAST;
        if UNLIKELY(config::compileToJasmine)
            defaultTarget = ArtifactKind::JasmineIR;

        compileUntil(compilation, defaultTarget);
    }
}