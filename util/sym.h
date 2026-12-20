#ifndef UTILITY_SYM_H
#define UTILITY_SYM_H

#include "util/hash.h"
#include "util/vec.h"
#include "util/io.h"

using Symbol = i32;

struct string_key {
    const i8* ptr;
    u32 length;
    u32 hash;

    inline string_key(slice<i8> str):
        string_key(str, ::hash(const_slice<i8>{ str.data(), str.size() })) {}

    inline string_key(const_slice<i8> str):
        string_key(str, ::hash(str)) {}

    inline string_key(slice<i8> str, u32 hash_in) {
        ptr = str.data();
        assert(str.size() < 0xffffffffu);
        length = str.size();
        hash = hash_in;
    }

    inline string_key(const_slice<i8> str, u32 hash_in) {
        ptr = str.data();
        assert(str.size() < 0xffffffffu);
        length = str.size();
        hash = hash_in;
    }

    inline bool operator==(const string_key& other) const {
        if (ptr == other.ptr)
            return true;
        if (length != other.length)
            return false;
        if (hash != other.hash)
            return false;
        if (!length)
            return true;
        if (*ptr != *other.ptr)
            return false;
        return memory::compare(ptr, other.ptr, length) == 0;
    }
};

inline u64 hash(const string_key& s) {
    return s.hash;
}

struct SymbolTable {
    vec<own_slice<i8>, 16> strings;
    map<string_key, Symbol, 16> strtab;

    inline Symbol get(const i8* str) {
        return get({ str, findc(str, '\0') });
    }

    inline Symbol get(const_slice<i8> str) {
        string_key key(str);
        auto size = strings.size();
        auto point = strtab.tryPut(key, size);
        if (!point.isNew)
            return point.pointer->value;
        auto own = str.dup();
        strings.push(move(own));
        new (point.pointer) entry<string_key, Symbol>(string_key(strings.back(), key.hash), strings.size() - 1);
        return strings.size() - 1;
    }

    inline Symbol operator[](const i8* str) {
        return get({ str, findc(str, '\0') });
    }

    inline Symbol operator[](const_slice<i8> str) {
        return get(str);
    }

    inline Symbol anon() {
        static u32 nextAnonSym = 0;

        slice<i8> buf = { new i8[32], 32 };
        strings.push(prints(buf, ".L", nextAnonSym ++).dup());
        return strings.size() - 1;
    }

    inline const_slice<i8> operator[](Symbol sym) const {
        return strings[sym];
    }

    inline const_slice<i8> get(Symbol sym) const {
        return strings[sym];
    }
};

#endif