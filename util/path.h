#ifndef UTILITY_PATH_H
#define UTILITY_PATH_H

#include "rt/def.h"
#include "util/utf.h"
#include "util/vec.h"

#if defined(RT_WINDOWS)
constexpr rune OSPathSeparators[2] = { '\\', '/' };
#else
constexpr rune OSPathSeparators[1] = { '/' };
#endif

constexpr bool isOSPathSeparator(rune r) {
    for (u32 i = 0; i < sizeof(OSPathSeparators) / sizeof(rune); i ++)
        if (r == OSPathSeparators[i])
            return true;
    return false;
}

constexpr bool isValidPathSegment(const_slice<i8> segment) {
    if (segment.size() > 0 && segment[0] == '.') {
        if (segment.size() == 1)
            return false;
        if (segment.size() == 2 && segment[1] == '.')
            return false;
    }
    return true;
}

struct Path {
    vec<own_slice<i8>, 4> segments;

    inline Path() {}

    inline Path(const_slice<i8> base) {
        append(base);
    }

    inline Path(Path&& other) {
        for (auto&& s : other.segments)
            segments.push(move(s));
        other.clear();
    }

    inline Path(const Path& other) {
        for (auto& s : other.segments)
            segments.push(s.dup());
    }

    inline Path& operator=(const Path& other) {
        if (this != &other) {
            segments.clear();
            for (auto& s : other.segments)
                segments.push(s.dup());
        }
        return *this;
    }

    inline Path& operator=(Path&& other) {
        if (this != &other) {
            segments.clear();
            for (auto&& s : other.segments)
                segments.push(move(s));
            other.clear();
        }
        return *this;
    }

    inline void clear() {
        segments.clear();
    }

    inline void append(const_slice<i8> path) {
        const i8* data = path.data();
        const i8* prev = data;
        const i8* iter = data;
        rune current;
        while (iter != path.end()) {
            iter = utf8_decode_forward(iter, &current);
            if (isOSPathSeparator(current)) {
                const i8* end = iter - current.bytes();
                if (end != prev)
                    segments.push(const_slice<i8>(prev, end - prev).dup());
                prev = iter;
            }
        }
        if (iter != prev)
            segments.push(const_slice<i8>(prev, iter - prev).dup());
    }

    inline void append(const Path& other) {
        for (const auto& segment : other.segments)
            append(segment);
    }

    inline void appendAndExpand(const_slice<i8> segment) {
        array<i8, 4096> buf;
        if (segment == cstring("."))
            return;
        if (segment == cstring("..")) {
            if (segments.size())
                segments.pop();
            return;
        }
        append(segment);
        auto bytes = to_bytes();
        auto deref = file::readlink(buf, bytes);
        if (deref.data() != bytes.data()) {
            clear();
            append(deref);
        }
    }

    inline void appendAndExpand(const Path& other) {
        for (const auto& segment : other.segments)
            appendAndExpand(segment);
    }

    inline own_slice<i8> to_bytes(bool absolute = true) const {
        static_assert(sizeof(OSPathSeparators));
        rune separator = OSPathSeparators[0];
        u32 computedLength = (absolute ? separator.bytes() : 0) + (segments.size() - 1) * separator.bytes();
        for (const auto& s : segments) computedLength += s.size();
        own_slice<i8> result = { new i8[computedLength], computedLength };
        i8* writer = result.data();
        if (absolute)
            *writer ++ = '/';
        for (u32 i = 0; i < segments.size(); i ++) {
            if (i)
                writer += utf8_encode(&separator, 1, writer, separator.bytes());
            memory::copy(writer, segments[i].data(), segments[i].size());
            writer += segments[i].size();
        }
        assert(writer == result.end());
        return result;
    }

    inline slice<i8> write_bytes(slice<i8> buffer) const {
        static_assert(sizeof(OSPathSeparators));
        rune separator = OSPathSeparators[0];
        u32 computedLength = 1 + (segments.size() - 1) * separator.bytes();
        for (const auto& s : segments) computedLength += s.size();
        buffer[0] = '/';
        i8* writer = buffer.data() + 1;
        for (u32 i = 0; i < segments.size(); i ++) {
            if (i)
                writer += utf8_encode(&separator, 1, writer, separator.bytes());
            memory::copy(writer, segments[i].data(), segments[i].size());
            writer += segments[i].size();
        }
        assert(writer == buffer.begin() + computedLength);
        return buffer.drop(computedLength);
    }

    inline Path subpath(const_slice<i8> name) const {
        Path result = *this;
        Path parsedChild(name);

        for (auto& s : parsedChild.segments)
            result.segments.push(move(s));
        parsedChild.segments.clear();
        return result;
    }

    inline Path parent() const {
        Path result = *this;
        delete[] result.segments.pop().data();
        return result;
    }

    inline static Path cwd() {
        Path path;
        array<i8, 4096> buf;
        path.append(file::cwd(buf));
        return path;
    }

    inline static Path absolute(const_slice<i8> path) {
        if (path.size() == 0)
            return Path();
        rune first;
        if (!utf8_decode(path.data(), path.size(), &first, 1).runes)
            return Path();
        Path result;
        array<i8, 4096> buf;
        if (!isOSPathSeparator(first))
            result.append(file::cwd(buf));
        Path relative(path);
        result.appendAndExpand(relative);
        return result;
    }

    inline static Path relative(const Path& base, const Path& path) {
        u32 skip = 0;
        for (u32 i = 0; i < min(base.segments.size(), path.segments.size()); i ++) {
            if (base.segments[i] != path.segments[i])
                break;
            skip = i + 1;
        }
        Path result;
        for (u32 i = skip; i < path.segments.size(); i ++)
            result.segments.push(path.segments[i].dup());
        return result;
    }

    inline bool exists() const {
        auto bytes = to_bytes();
        auto fd = file::open(bytes, file::READ);
        delete[] bytes.data();
        if (fd == -1)
            return false;
        file::close(fd);
        return true;
    }
};

inline const_slice<i8> basename(const_slice<i8> name) {
    for (i64 i = i64(name.size()) - 1; i >= 0; i --)
        if (name[i] == '.')
            return { name.data(), i };
    return name;
}

#endif