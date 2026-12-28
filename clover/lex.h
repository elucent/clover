#ifndef CLOVER_LEX_H
#define CLOVER_LEX_H

#include "clover/compilation.h"
#include "clover/load.h"
#include "util/sym.h"

namespace clover {
    struct Token {
        Symbol token;
        Pos pos;

        inline Token(Symbol token_in, Pos pos_in):
            token(token_in), pos(pos_in) {}

        inline bool operator==(const Token& other) const {
            return token == other.token && pos == other.pos;
        }

        inline bool operator!=(const Token& other) const {
            return token != other.token || pos != other.pos;
        }

        inline PosRange span(SymbolTable* syms) {
            return { pos, pos.withOffset(syms->strings[token.symbol].size()) };
        }
    };

    static_assert(sizeof(Token) == 8);

    struct IndexedToken : public Token {
        static constexpr u32 InvalidIndex = 0x7fffffffu;

        u32 index;

        inline IndexedToken():
            Token(ReservedSymbols::MetaNone, {}), index(InvalidIndex) {}

        inline IndexedToken(Symbol token_in, Pos pos_in, u32 index_in):
            Token(token_in, pos_in), index(index_in) {}

        inline IndexedToken(Token token_in, u32 index_in):
            Token(token_in), index(index_in) {}
    };

    inline IndexPair<u32, u32> getOrigin(IndexPair<u32, u32> pos) {
        return pos;
    }

    inline IndexPair<u32, u32> getOrigin(IndexedToken token) {
        return { token.index, token.index };
    }

    inline IndexPair<u32, u32> getOrigin(NoOriginTag n) {
        return { IndexedToken::InvalidIndex, IndexedToken::InvalidIndex };
    }

    struct Tokens : public ArtifactData {
        const_slice<i8> source;
        vec<Token, 32> tokens;
        vec<u32> lineOffsets;

        Tokens(Artifact* artifact, const_slice<i8> source);
        ~Tokens() override;

        maybe<const_slice<i8>> getSource() override;
        maybe<const_slice<u32>> getLineOffsets() override;
        const_slice<i8> takeSource();
        void print(Compilation* compilation) override;
        u64 reportSize() override;
    };

    NOINLINE const_slice<Token> lex(Compilation* compilation, const_slice<i8> source);
    NOINLINE Artifact* lex(Artifact* artifact);
}

#endif