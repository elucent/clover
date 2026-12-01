#include "clover/ast.h"
#include "clover/load.h"
#include "clover/gen.h"
#include "util/config.h"
#include "asm/arch.h"

using namespace clover;

#ifdef RT_LINUX
#include "unistd.h"
#endif

Directory* getInstallDirectory(Compilation* compilation) {
    const_slice<i8> pathstr;
    #ifdef RT_LINUX
        i8 buf[1024];
        auto len = readlink("/proc/self/exe", buf, 1024);
        if (len <= 0)
            panic("Failed to locate compiler installation directory.");
        pathstr = { buf, len };
    #else
        #error "Function not implemented for platform: getInstallDirectory"
    #endif

    if UNLIKELY(config::verboseSearchDirectories)
        println("[FILE]\tFound compiler install directory ", pathstr);
    Path path(pathstr);
    Directory* result = compilation->root;
    for (const auto& s : path.segments.take(path.segments.size() - 1))
        result = result->ensureDirectoryByName(compilation->sym(s));
    return result;
}

i32 main(i32 argc, i8** argv, i8** envp) {
    process::init(argc, argv, envp);

    parseOptions(argc, argv);

    Compilation compilation;
    auto installDir = getInstallDirectory(&compilation);
    compilation.searchDirectories.push(installDir);

    const_slice<i8> firstPath, outputFile = cstring("");
    bool compileToObject = false; // Default to executable
    bool isImmediatelyExecuted = false;
    u32 numSourceFiles = 0;

    vec<const_slice<i8>> linkerArgs, subArgv;

    for (u32 i = 1; i < argc; i ++) {
        auto arg = cstring(argv[i]);
        auto parseMultiCharArgument = [&](const_slice<i8> arg) {
            for (u32 i = 0; i < arg.size(); i ++) switch (arg[i]) {
                case 'c':
                    compileToObject = true;
                    break;
                default:
                    panic("Unexpected char '", arg[i], "' in multi-char argument '-", arg, "'.");
            }
        };
        if (arg[0] == '-') switch (arg[1]) {
            case '-':
                for (i ++; i < argc; i ++)
                    subArgv.push(cstring(argv[i]));
                break;
            case 'l':
            case 'L':
                linkerArgs.push(cstring(argv[i]));
                break;
            case 'e': {
                if (numSourceFiles > 0)
                    panic("Can't specify inline source with '-e' in same command as file sources.");
                i ++;
                addSourceString(&compilation, cstring("<command-line>"), cstring(argv[i]));
                isImmediatelyExecuted = true;
                break;
            }
            case 'o': {
                i ++;
                if (i >= argc)
                    panic("Expected path argument after '-o'.");
                outputFile = cstring(argv[i]);
                break;
            }
            case 'O':
                switch (arg[2]) {
                    case '0' ... '3': compilation.optimizationLevel = arg[2] - '0'; break;
                    default:
                        panic("Unrecognized optimization level '", arg[2], "' (options are 0, 1, 2, 3).");
                }
                break;
            case 'I':
                compilation.addSearchDirectory(arg.drop(2));
                break;
            case 'c':
                parseMultiCharArgument(arg.drop(1));
                break;
            default:
                panic("Unrecognized command-line argument '", arg, "'.");
        } else {
            auto path = cstring(argv[i]);
            Artifact* artifact = addSourceFile(&compilation, path);
            if (!artifact)
                panic("Could not open file at path '", path, "'.");
            numSourceFiles ++;
            firstPath = path;
        }
    }

    if (numSourceFiles > 1 && compileToObject)
        panic("TODO: Implement assembly object concatenation so we can compile multiple sources to a single relocatable object.");

    compile(&compilation);
    if UNLIKELY(config::printProducts)
        compilation.forEachArtifact([](Artifact* artifact) { artifact->print(); });

    if (outputFile.size() > 0)
        isImmediatelyExecuted = false;
    else {
        outputFile = cstring("a.out");
        isImmediatelyExecuted = true;
    }

    if (compileToObject) {
        if (outputFile.size() == 0) { // Implicitly use modified name of first source as object.
            i32 lastDot = -1;
            for (u32 j = 0; j < firstPath.size(); j ++) if (firstPath[j] == '.') lastDot = j;
            vec<i8> newPath;
            for (u32 j = 0; j < (lastDot > 0 ? lastDot : firstPath.size()); j ++)
                newPath.push(firstPath[j]);
            newPath.push('.');
            newPath.push('o');
            outputFile = newPath.take_slice();
        }
        vec<JasmineAssembly> assemblies;
        compilation.forEachArtifact([&](Artifact* artifact) {
            assert(artifact->kind == ArtifactKind::Assembly);
            assemblies.push(takeAssembly(artifact));
        });
        JasmineAssembly combined = jasmine_join_assemblies_in_place(assemblies.data(), assemblies.size());
        jasmine_write_relocatable_elf_object(combined, outputFile.data(), outputFile.size());
        jasmine_destroy_assembly(combined);
    } else {
        if (outputFile.size() == 0) { // Implicitly use modified name of first source as object.
            i32 lastDot = -1;
            for (u32 j = 0; j < firstPath.size(); j ++) if (firstPath[j] == '.') lastDot = j;
            vec<i8> newPath;
            for (u32 j = 0; j < (lastDot > 0 ? lastDot : firstPath.size()); j ++)
                newPath.push(firstPath[j]);
            newPath.push('.');
            newPath.push('o');
            outputFile = newPath.take_slice();
        } else {
            // Ensure ends with .o
            vec<i8> newPath;
            newPath.append(outputFile);
            if (newPath.size() < 2 || newPath.back() != 'o' || newPath[newPath.size() - 1] != '.') {
                newPath.push('.');
                newPath.push('o');
            }
            outputFile = newPath.take_slice();
        }
        vec<JasmineAssembly> assemblies;
        assemblies.push(createEntrypoint(&compilation));
        compilation.forEachArtifact([&](Artifact* artifact) {
            assert(artifact->kind == ArtifactKind::Assembly);
            assemblies.push(takeAssembly(artifact));
        });
        JasmineAssembly combined = jasmine_join_assemblies_in_place(assemblies.data(), assemblies.size());
        jasmine_write_relocatable_elf_object(combined, outputFile.data(), outputFile.size());

        vec<const_slice<i8>> args;
        #ifdef RT_ASAN
            args.push(cstring("clang"));
        #else
            args.push(cstring("ld"));
        #endif
        args.push(cstring("-z"));
        args.push(cstring("noexecstack"));

        // TODO: Actually look this up instead of hardcoding it lol.
        args.push(cstring("-dynamic-linker"));
        args.push(cstring("/lib64/ld-linux-x86-64.so.2"));

        args.push(outputFile);
        args.push(cstring("-o"));
        args.push(outputFile.take(outputFile.size() - 2));

        array<i8, 1024> buf;
        args.push(prints(buf, "-L", installDir));
        args.push(cstring("-lclrt"));
        args.push(cstring("-lc"));
        #ifdef RT_ASAN
            args.push(cstring("-fsanitize=undefined,address,leak"));
        #endif
        args.append(linkerArgs);
        process::exec(cstring("/usr/bin/env"), args);
        file::remove(outputFile);

        jasmine_destroy_assembly(combined);

        if (isImmediatelyExecuted) {
            array<i8, 256> buffer;
            process::exec(prints(buffer, "./", outputFile.take(outputFile.size() - 2)), subArgv);
            file::remove(outputFile.take(outputFile.size() - 2));
        }
    }

    process::deinit();
    return 0;
}