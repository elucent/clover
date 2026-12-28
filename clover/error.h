#ifndef CLOVER_ERROR_H
#define CLOVER_ERROR_H

#include "clover/limits.h"
#include "util/str.h"
#include "util/config.h"
#include "clover/location.h"

namespace clover {
    struct AST;
    struct ChangePosition;
    struct ArtifactData;

    struct Note {
        ArtifactData* module;
        union {
            IndexPair<u32, u32> origin;
            struct { NodeIndex node; i32 child; };
            Pos pos;
        };
        own_slice<i8> message;
        bool isNode, isPos;

        inline virtual ~Note() {
        }

        inline Note(ArtifactData* module_in, Pos pos_in, own_slice<i8>&& message_in):
            module(module_in), pos(pos_in), message(move(message_in)), isNode(false), isPos(true) {}

        inline Note(ArtifactData* module_in, Pos pos_in, const_slice<i8> message_in):
            Note(module_in, pos_in, message_in.dup()) {}

        template<typename... Args>
        inline Note(ArtifactData* module_in, Pos pos_in, const Args&... args):
            Note(module_in, pos_in, tostring(args...)) {}

        inline Note(ArtifactData* module_in, IndexPair<u32, u32> origin_in, own_slice<i8>&& message_in):
            module(module_in), origin(origin_in), message(move(message_in)), isNode(false), isPos(false) {}

        inline Note(ArtifactData* module_in, IndexPair<u32, u32> origin_in, const_slice<i8> message_in):
            Note(module_in, origin_in, message_in.dup()) {}

        template<typename... Args>
        inline Note(ArtifactData* module_in, IndexPair<u32, u32> origin_in, const Args&... args):
            Note(module_in, origin_in, tostring(args...)) {}

        inline Note(ArtifactData* module_in, AST node_in, const_slice<i8> message_in);
        inline Note(ArtifactData* module_in, AST node_in, own_slice<i8>&& message_in);
        template<typename... Args>
        inline Note(ArtifactData* module_in, AST node_in, const Args&... args);

        inline Note(ArtifactData* module_in, ChangePosition node_in, const_slice<i8> message_in);
        inline Note(ArtifactData* module_in, ChangePosition node_in, own_slice<i8>&& message_in);
        template<typename... Args>
        inline Note(ArtifactData* module_in, ChangePosition node_in, const Args&... args);
    };

    struct Error : public Note {
        own<Error> next;
        vec<own<Note>, 2> notes;

        inline Error(ArtifactData* module_in, Pos pos_in, const_slice<i8> message_in):
            Note(module_in, pos_in, message_in), next(nullptr) {}

        inline Error(ArtifactData* module_in, Pos pos_in, own_slice<i8>&& message_in):
            Note(module_in, pos_in, move(message_in)), next(nullptr) {}

        template<typename... Args>
        inline Error(ArtifactData* module_in, Pos pos_in, const Args&... args):
            Error(module_in, pos_in, tostring(args...)) {}

        inline Error(ArtifactData* module_in, IndexPair<u32, u32> origin_in, const_slice<i8> message_in):
            Note(module_in, origin_in, message_in), next(nullptr) {}

        inline Error(ArtifactData* module_in, IndexPair<u32, u32> origin_in, own_slice<i8>&& message_in):
            Note(module_in, origin_in, move(message_in)), next(nullptr) {}

        template<typename... Args>
        inline Error(ArtifactData* module_in, IndexPair<u32, u32> origin_in, const Args&... args):
            Error(module_in, origin_in, tostring(args...)) {}

        inline Error(ArtifactData* module_in, AST node_in, const_slice<i8> message_in);
        inline Error(ArtifactData* module_in, AST node_in, own_slice<i8>&& message_in);
        template<typename... Args>
        inline Error(ArtifactData* module_in, AST node_in, const Args&... args);

        inline Error(ArtifactData* module_in, ChangePosition node_in, const_slice<i8> message_in);
        inline Error(ArtifactData* module_in, ChangePosition node_in, own_slice<i8>&& message_in);
        template<typename... Args>
        inline Error(ArtifactData* module_in, ChangePosition node_in, const Args&... args);

        PREVENT_COPYING(Error);
        PREVENT_MOVING(Error);

        template<typename... Args>
        inline Error& note(ArtifactData* module, Pos pos, const Args&... args);
        template<typename OriginLike, typename... Args>
        inline Error& note(ArtifactData* module, OriginLike pos, const Args&... args);
        template<typename... Args>
        inline Error& note(ArtifactData* module, AST ast, const Args&... args);
        template<typename... Args>
        inline Error& note(ArtifactData* module, ChangePosition ast, const Args&... args);
    };

    struct IndexedAST;

    inline IndexPair<u32, u32> getOrigin(IndexedAST ast);

    template<typename... Args>
    inline Error& error(ArtifactData* module, AST ast, const Args&... args);
    template<typename... Args>
    inline Error& note(ArtifactData* module, AST ast, const Args&... args);
    template<typename... Args>
    inline Error& error(ArtifactData* module, ChangePosition ast, const Args&... args);
    template<typename... Args>
    inline Error& note(ArtifactData* module, ChangePosition ast, const Args&... args);
}

#endif