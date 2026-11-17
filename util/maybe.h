#ifndef UTILITY_MAYBE_H
#define UTILITY_MAYBE_H

#include "rt/def.h"

template<typename T>
struct alignas(T) generic_repr {
    u8 bytes[sizeof(T)];
    bool exists;

    inline const u8* data() const {
        return bytes;
    }

    inline u8* data() {
        return bytes;
    }

    inline bool valid() const {
        return exists;
    }

    inline void validate() {
        exists = true;
    }

    inline void invalidate() {
        exists = false;
    }
};

template<typename T>
struct alignas(const_slice<T>) slice_repr {
    constexpr static u32 PtrOffset = offsetof(const_slice<T>, items) / sizeof(u64);

    union {
        u8 bytes[sizeof(const_slice<T>)];
        u64 words[2];
    };

    inline const u8* data() const {
        return bytes;
    }

    inline u8* data() {
        return bytes;
    }

    inline bool valid() const {
        return !!words[PtrOffset];
    }

    inline void validate() {
        assert(valid());
    }

    inline void invalidate() {
        words[PtrOffset] = 0;
    }
};

template<typename T>
struct alignas(T*) ptr_repr {
    union {
        u8 bytes[sizeof(T*)];
        u64 word;
    };

    inline const u8* data() const {
        return bytes;
    }

    inline u8* data() {
        return bytes;
    }

    inline bool valid() const {
        return !!word;
    }

    inline void validate() {
        assert(valid());
    }

    inline void invalidate() {
        word = 0;
    }
};

template<typename T>
struct maybe_repr {
    using type = generic_repr<T>;
};

template<typename U>
struct maybe_repr<U*> {
    using type = ptr_repr<U>;
};

template<typename U>
struct maybe_repr<const U*> {
    using type = ptr_repr<U>;
};

template<typename U>
struct maybe_repr<const_slice<U>> {
    using type = slice_repr<U>;
};

template<typename U>
struct maybe_repr<slice<U>> {
    using type = slice_repr<U>;
};

template<typename U>
struct maybe_repr<own_slice<U>> {
    using type = slice_repr<U>;
};

template<typename T>
struct alignas(T) maybe {
    maybe_repr<T>::type repr;

    inline static maybe someOf(const T& t) {
        maybe m;
        new (m.repr.data()) T(t);
        m.repr.validate();
        return m;
    }

    inline static maybe someOf(T&& t) {
        maybe m;
        new (m.repr.data()) T(move(t));
        m.repr.validate();
        return m;
    }

    template<typename... Args>
    inline static maybe some(Args&&... args) {
        maybe m;
        new (m.repr.data()) T(forward<Args>(args)...);
        m.repr.validate();
        return m;
    }

    inline static maybe none() {
        maybe m;
        m.repr.invalidate();
        return m;
    }

    inline maybe() {
        repr.invalidate();
    }

    inline T& get() {
        return *(T*)repr.data();
    }

    inline const T& get() const {
        return *(const T*)repr.data();
    }

    inline T&& take() {
        return move(get());
    }

    inline ~maybe() {
        if (repr.valid())
            get().~T();
    }

    inline maybe(const maybe& m) {
        if (m) {
            new (repr.data()) T(m.get());
            repr.validate();
        } else
            repr.invalidate();
    }

    inline maybe& operator=(const maybe& m) {
        if (&m != this) {
            if (repr.valid())
                get().~T();
            if (m) {
                new (repr.data()) T(m.get());
                repr.validate();
            } else
                repr.invalidate();
        }
        return *this;
    }

    inline maybe(maybe&& m) {
        if (m) {
            new (repr.data()) T(m.take());
            m.repr.invalidate();
            repr.validate();
        } else
            repr.invalidate();
    }

    inline maybe& operator=(maybe&& m) {
        if (&m != this) {
            if (repr.valid())
                get().~T();
            if (m) {
                new (repr.data()) T(m.take());
                m.repr.invalidate() = false;
                repr.validate();
            } else
                repr.invalidate();
        }
        return *this;
    }

    inline operator bool() const { return repr.valid(); }
    inline T& operator*() { return get(); }
    inline const T& operator*() const { return get(); }
    inline T* operator->() { return &get(); }
    inline const T* operator->() const { return &get(); }
};

template<typename T>
inline maybe<T> some(const T& t) {
    return maybe<T>::someOf(t);
}

template<typename T>
inline maybe<T> some(T&& t) {
    return maybe<T>::someOf(move(t));
}

template<typename T, typename... Args>
inline maybe<T> some(Args&&... args) {
    return maybe<T>::some(forward<Args>(args)...);
}

template<typename T>
inline maybe<T> none() {
    return maybe<T>::none();
}

#endif