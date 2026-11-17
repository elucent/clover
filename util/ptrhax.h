#ifndef UTILITY_POINTER_HACKS_H
#define UTILITY_POINTER_HACKS_H

#include "rt/def.h"
#include "util/endian.h"

template<typename T>
struct packed;

template<typename T>
struct packed<T*> {
#ifdef RT_48BIT_ADDRESS
    u8 bytes[6];

    inline packed() {
        pack(nullptr);
    }

    inline packed(T* ptr) {
        pack(ptr);
    }

    inline void pack(T* ptr) {
        uptr u = uptr(ptr);
        store<u32>(u & 0xffffffffu, bytes);
        store<u16>(u >> 32, bytes + 4);
    }

    inline T* unpack() {
        uptr u =  (uptr)load<u32>(bytes) | (uptr)load<u16>(bytes + 4) << 32;
        return (T*)u;
    }

    inline const T* unpack() const {
        uptr u =  (uptr)load<u32>(bytes) | (uptr)load<u16>(bytes + 4) << 32;
        return (const T*)u;
    }
#else
    u8 bytes[sizeof(T*)];

    inline packed_ptr(T* ptr) {
        store<T*>(ptr, bytes);
    }

    inline void pack(T* ptr) {
        store<T*>(ptr, bytes);
    }

    inline T* unpack() {
        return load<T*>(bytes);
    }

    inline const T* unpack() const {
        return load<const T*>(bytes);
    }
#endif
    inline const T* operator->() const {
        return unpack();
    }

    inline T* operator->() {
        return unpack();
    }

    inline const T* get() const {
        return unpack();
    }

    inline T* get() {
        return unpack();
    }

    inline const T& operator*() const {
        return *unpack();
    }

    inline T& operator*() {
        return *unpack();
    }

    inline packed& operator+=(uptr u) {
        pack(unpack() + u);
        return *this;
    }

    inline packed& operator-=(uptr u) {
        pack(unpack() + u);
        return *this;
    }

    inline packed& operator++() {
        return operator+=(1);
    }

    inline packed& operator--() {
        return operator-=(1);
    }

    inline packed& operator++(int) {
        auto old = *this;
        operator+=(1);
        return old;
    }

    inline packed& operator--(int) {
        auto old = *this;
        operator-=(1);
        return old;
    }

    inline explicit operator bool() const {
        return unpack();
    }

    template<typename U>
    inline bool operator==(const packed<U>& other) {
        return (void*)other.unpack() == (void*)unpack();
    }

    template<typename U>
    inline bool operator==(const U* other) {
        return (void*)other == (void*)unpack();
    }

    template<typename U>
    inline bool operator!=(const packed<U>& other) {
        return (void*)other.unpack() != (void*)unpack();
    }

    template<typename U>
    inline bool operator!=(const U* other) {
        return (void*)other != (void*)unpack();
    }

    template<typename U>
    inline explicit operator U*() const {
        return (U*)unpack();
    }

    template<typename U>
    inline explicit operator const U*() const {
        return (const U*)unpack();
    }
};

#ifdef RT_48BIT_ADDRESS
static_assert(sizeof(packed<i32*>) == 6);
#endif

template<typename T>
inline packed<T*> operator+(packed<T*> p, iptr diff) {
    return p.unpack() + diff;
}

template<typename T>
inline packed<T*> operator-(packed<T*> p, iptr diff) {
    return p.unpack() - diff;
}

template<typename T>
inline i32 operator<=>(packed<T*> p, packed<T*> o) {
    return p.unpack() <=> o.unpack();
}

template<typename T>
inline i32 operator<=>(packed<T*> p, T* o) {
    return p.unpack() <=> o;
}

template<typename Ptr, typename Extra>
struct ptr_tuple {
    packed<Ptr> ptr;
    Extra extra;

    inline void setPtr(const Ptr& p) {
        ptr.pack(p);
    }

    inline void setPtr(Ptr&& p) {
        ptr.pack(move(p));
    }

    inline packed<Ptr>& pointer() {
        return ptr;
    }

    inline const packed<Ptr>& pointer() const {
        return ptr;
    }

    inline Extra& tag() {
        return extra;
    }

    inline Extra tag() const {
        return extra;
    }

    inline void setTag(Extra e) {
        extra = e;
    }

    inline ptr_tuple(const Ptr& ptr_in, Extra extra_in) {
        setPtr(ptr_in);
        setTag(extra_in);
    }

    inline ptr_tuple(Ptr&& ptr_in, Extra extra_in) {
        setPtr(move(ptr_in));
        setTag(extra_in);
    }
};

enum class PtrTupleEnumSize : u16 {
    Whatever
};

#ifdef RT_48BIT_ADDRESS
static_assert(sizeof(ptr_tuple<i32*, PtrTupleEnumSize>) == 8);
#endif

#endif