#ifndef UTILITY_RC_H
#define UTILITY_RC_H

#include "rt/def.h"
#include "util/malloc.h"
#include "util/ptrhax.h"
#include "util/maybe.h"

template<typename T>
struct own {
    T* ptr;

    inline own():
        ptr(nullptr) {}

    inline own(decltype(nullptr)):
        ptr(nullptr) {}

    ~own() {
        if (ptr)
            delete ptr;
    }

    template<typename U, typename Check = decltype(static_cast<T*>(declval<U*>()))>
    own(own<U>&& other): ptr(other.ptr) {
        other.ptr = nullptr;
    }

    own(const own<T>& other) = delete;
    own& operator=(const own& other) = delete;

    own(own&& other): ptr(other.ptr) {
        other.ptr = nullptr;
    }

    own& operator=(own&& other) {
        if (this != &other) {
            if (ptr)
                delete ptr;
            ptr = other.ptr;
            other.ptr = nullptr;
        }
        return *this;
    }

    own(packed<own<T>>&& other):
        ptr(other.take()) {}

    own& operator=(packed<own<T>>&& other) {
        if (this != (own*)&other) {
            if (ptr)
                delete ptr;
            ptr = other.take();
        }
        return *this;
    }

    const T& operator*() const {
        return *ptr;
    }

    T& operator*() {
        return *ptr;
    }

    explicit operator bool() const {
        return ptr;
    }

    const T* operator->() const {
        return ptr;
    }

    T* operator->() {
        return ptr;
    }

    template<typename U>
    const U* as() const {
        return (U*)ptr;
    }

    template<typename U>
    U* as() {
        return (U*)ptr;
    }

    const T* get() const {
        return ptr;
    }

    T* take() {
        auto result = ptr;
        ptr = nullptr;
        return result;
    }

    T* get() {
        return ptr;
    }
};

template<typename T, typename... Args>
inline own<T> box(Args&&... args) {
    own<T> p;
    p.ptr = new T(forward<decltype(args)>(args)...);
    return p;
}

template<typename T>
inline own<T> adopt(T* raw) {
    own<T> p;
    p.ptr = raw;
    return p;
}

template<typename T>
struct rc {
    union pointee {
        i64 words[0];
        i8 data[0];
    };

    template<typename U>
    union concrete_pointee {
        i8 data[sizeof(U)];
    };

    struct blob {
        i64 count;
        pointee payload;
    };

    template<typename U>
    struct concrete_blob {
        i64 count;
        concrete_pointee<U> payload;
    };

    pointee* ptr;

    inline static void ref(pointee* ptr) {
        if (ptr) ptr->words[-1] ++;
    }

    inline static void deref(pointee* ptr) {
        if (ptr && !--ptr->words[-1]) {
            ((T*)ptr)->~T();
            delete (ptr->words - 1);
            ptr = nullptr;
        }
    }

    inline void ref() {
        ref(ptr);
    }

    inline void deref() {
        deref(ptr);
    }

    rc(): ptr(nullptr) {}

    inline rc(decltype(nullptr)):
        ptr(nullptr) {}

    rc(pointee* ptr_in): ptr(ptr_in) {}

    ~rc() {
        deref();
    }

    rc(const rc& other): ptr(other.ptr) {
        ref();
    }

    template<typename U, typename Check = decltype(static_cast<T>(declval<U>()))>
    rc(const rc<U>& other): ptr((pointee*)other.ptr) {
        ref();
    }

    template<typename U, typename Check = decltype(static_cast<T*>(declval<U*>()))>
    rc(rc<U>&& other): ptr((pointee*)other.ptr) {
        other.ptr = nullptr;
    }

    rc& operator=(const rc& other) {
        if (this != &other) {
            deref();
            ptr = other.ptr;
            ref();
        }
        return *this;
    }

    rc(rc&& other): ptr(other.ptr) {
        other.ptr = nullptr;
    }

    rc& operator=(rc&& other) {
        if (this != &other) {
            deref();
            ptr = other.ptr;
            other.ptr = nullptr;
        }
        return *this;
    }

    rc(const packed<rc<T>>& other): ptr((pointee*)other.unpack()) {
        ref();
    }

    template<typename U, typename Check = decltype(static_cast<T>(declval<U>()))>
    rc(const packed<rc<U>>& other): ptr((pointee*)other.unpack()) {
        ref();
    }

    rc& operator=(const packed<rc<T>>& other) {
        if (this != (rc<T>*)&other) {
            deref();
            ptr = other.unpack();
            ref();
        }
        return *this;
    }

    rc(packed<rc<T>>&& other):
        ptr(other.take()) {}

    rc& operator=(packed<rc<T>>&& other) {
        if (this != (rc<T>*)&other) {
            deref();
            ptr = other.take();
        }
        return *this;
    }

    const T& operator*() const {
        return *(const T*)ptr->data;
    }

    T& operator*() {
        return*(T*)ptr->data;
    }

    explicit operator bool() const {
        return ptr;
    }

    const T* operator->() const {
        return (const T*)ptr->data;
    }

    T* operator->() {
        return (T*)ptr->data;
    }

    inline const T* get() const {
        return (const T*)ptr->data;
    }

    inline T* get() {
        return (T*)ptr->data;
    }

    pointee* take() {
        auto result = ptr;
        ptr = nullptr;
        return result;
    }

    template<typename U>
    inline rc<U> as() const {
        rc<U> newref;
        static_cast<U*>((T*)ptr);
        newref.ptr = (typename rc<U>::pointee*)(ptr);
        ptr->words[-1] ++;
        return newref;
    }
};

template<typename T, typename... Args>
inline rc<T> ref(Args&&... args) {
    rc<T> r;
    r.ptr = (typename rc<T>::pointee*)&(new typename rc<T>::template concrete_blob<T>)->payload;
    r.ptr->words[-1] = 1;
    new ((T*)r.ptr->data) T(forward<decltype(args)>(args)...);
    return r;
}

template<typename T>
inline rc<T> reref(T* ptr) {
    rc<T> r;
    r.ptr = (typename rc<T>::pointee*)ptr;
    r.ptr->words[-1] ++;
    return r;
}

template<typename T>
struct packed<own<T>> : public packed<T*> {
    inline packed() {
        packed<T*>::pack(nullptr);
    }

    inline packed(own<T>&& ptr) {
        packed<T*>::pack(ptr.take());
    }

    inline ~packed() {
        if (unpack())
            delete unpack();
    }

    inline packed(packed<T>&& other) {
        packed<T*>::pack(other.unpack());
        other.packed<T*>::pack(nullptr);
    }

    inline packed& operator=(packed&& other) {
        if (this != &other) {
            if (unpack())
                delete unpack();
            packed<T*>::pack(other.unpack());
            other.packed<T*>::pack(nullptr);
        }
        return *this;
    }

    inline packed(const packed& other) = delete;
    inline packed& operator=(const packed& other) = delete;

    inline void pack(own<T>&& ptr) {
        auto existing = packed<T*>::unpack();
        if (existing)
            delete existing;
        packed<T*>::pack(ptr.take());
    }

    inline T* unpack() {
        return packed<T*>::unpack();
    }

    inline const T* unpack() const {
        return packed<T*>::unpack();
    }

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

    explicit operator bool() const {
        return unpack();
    }

    inline T* take() {
        auto result = unpack();
        packed<T*>::pack(nullptr);
        return result;
    }

    inline packed& operator+=(uptr u) = delete;
    inline packed& operator-=(uptr u) = delete;
    inline packed& operator++() = delete;
    inline packed& operator--() = delete;
    inline packed& operator++(int) = delete;
    inline packed& operator--(int) = delete;
};

template<typename T>
struct packed<rc<T>> : public packed<typename rc<T>::pointee*> {
    using Pointee = typename rc<T>::pointee;

    inline packed() {
        packed<Pointee*>::pack(nullptr);
    }

    inline packed(const rc<T>& ptr) {
        rc<T> copy = ptr;
        packed<Pointee*>::pack(copy.take());
    }

    inline packed(rc<T>&& ptr) {
        packed<Pointee*>::pack(ptr.take());
    }

    inline void destruct() {
        if (unpack())
            rc<T>::deref((Pointee*)unpack());
    }

    inline ~packed() {
        destruct();
    }

    inline packed(const packed& other) {
        packed<Pointee*>::pack((Pointee*)other.unpack());
        rc<T>::ref((Pointee*)unpack());
    }

    inline packed(packed&& other) {
        packed<Pointee*>::pack((Pointee*)other.unpack());
        other.packed<Pointee*>::pack(nullptr);
    }

    inline packed& operator=(const packed& other) {
        if (this != &other) {
            destruct();
            packed<Pointee*>::pack((Pointee*)other.unpack());
            rc<T>::ref(unpack());
        }
        return *this;
    }

    inline packed& operator=(packed&& other) {
        if (this != &other) {
            destruct();
            packed<Pointee*>::pack((Pointee*)other.unpack());
            other.packed<Pointee*>::pack(nullptr);
        }
        return *this;
    }

    inline void pack(rc<T>&& ptr) {
        auto existing = packed<T*>::unpack();
        if (existing)
            delete existing;
        packed<T*>::pack(ptr.take());
    }

    inline T* unpack() {
        return (T*)packed<Pointee*>::unpack();
    }

    inline const T* unpack() const {
        return (const T*)packed<Pointee*>::unpack();
    }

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

    explicit operator bool() const {
        return unpack();
    }

    inline Pointee* take() {
        auto result = packed<Pointee*>::unpack();
        packed<Pointee*>::pack(nullptr);
        return result;
    }

    inline packed& operator+=(uptr u) = delete;
    inline packed& operator-=(uptr u) = delete;
    inline packed& operator++() = delete;
    inline packed& operator--() = delete;
    inline packed& operator++(int) = delete;
    inline packed& operator--(int) = delete;
};

static_assert(sizeof(packed<rc<i32>>) == 6);
static_assert(alignof(packed<rc<i32>>) == 1);
static_assert(sizeof(ptr_tuple<rc<i32>, i16>) == 8);
static_assert(alignof(ptr_tuple<rc<i32>, i16>) == 2);

template<typename U>
struct maybe_repr<own<U>> {
    using type = ptr_repr<U>;
};

template<typename U>
struct maybe_repr<rc<U>> {
    using type = ptr_repr<U>;
};

#endif