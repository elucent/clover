#ifndef CLOVER_VALUE_H
#define CLOVER_VALUE_H

#include "clover/type.h"
#include "util/rc.h"
#include "util/ptrhax.h"

namespace clover {
    struct Counted {
        i64 count;
    };

    struct IndexedProps;
    struct KeyedProps;

    struct Object {
        IndexedProps* indices;
        KeyedProps* keys;
    };

    inline void ref(IndexedProps* props);
    inline void deref(IndexedProps* props);
    inline void ref(KeyedProps* props);
    inline void deref(KeyedProps* props);

    struct Value {
        enum Kind : u8 {
            Int, Unsigned, Error, Undefined, Float, Char, Bool, Obj
        };
        union {
            i64 i;
            u64 u;
            f64 f;
            bool b;
            u32 ch;
            void* ptr;
            TypeIndex t;
            u64 bits;
        };
        ptr_tuple<u8*, Kind> kindAndPointer;

        inline Object getObj() const {
            return { (IndexedProps*)ptr, (KeyedProps*)kindAndPointer.pointer() };
        }

        inline void setObj(Object obj) {
            if (indexedProps() != obj.indices) {
                ref(obj.indices);
                deref(indexedProps());
                ptr = obj.indices;
            }
            if (keyedProps() != obj.keys) {
                ref(obj.keys);
                deref(keyedProps());
                kindAndPointer.setPtr((u8*)obj.keys);
            }
        }

        inline const IndexedProps* indexedProps() const {
            return (const IndexedProps*)ptr;
        }

        inline IndexedProps* indexedProps() {
            return (IndexedProps*)ptr;
        }

        inline const KeyedProps* keyedProps() const {
            return (const KeyedProps*)kindAndPointer.pointer();
        }

        inline KeyedProps* keyedProps() {
            return (KeyedProps*)kindAndPointer.pointer();
        }

        inline void refObj() {
            ref(indexedProps());
            ref(keyedProps());
        }

        inline void derefObj() {
            deref(indexedProps());
            deref(keyedProps());
        }

        inline Value(): kindAndPointer(nullptr, Undefined) {
            bits = 0;
        }

        inline Value(Object object): kindAndPointer((u8*)object.keys, Obj) {
            ptr = object.indices;
            refObj();
        }

        inline Kind kind() const {
            return kindAndPointer.tag();
        }

        inline void setKind(Kind kind) {
            kindAndPointer.setTag(kind);
        }

        inline bool isError() const {
            return kind() == Error;
        }

        inline bool isObj() const {
            return kind() >= Obj;
        }

        inline bool isAnyInt() const {
            return kind() <= Unsigned;
        }

        inline ~Value() {
            if (isObj())
                derefObj();
        }

        inline Value(const Value& other): kindAndPointer(other.kindAndPointer) {
            bits = other.bits;
            if (isObj())
                refObj();
        }

        inline Value& operator=(const Value& other) {
            if (&other != this) {
                if (isObj())
                    derefObj();
                kindAndPointer = other.kindAndPointer;
                bits = other.bits;
                if (isObj())
                    refObj();
            }
            return *this;
        }

        inline Value(Value&& other): kindAndPointer(other.kindAndPointer) {
            bits = other.bits;
            other.setKind(Value::Undefined); // This is to prevent the other value from referencing its object, if it had one.
        }

        inline Value& operator=(Value&& other) {
            if (&other != this) {
                if (isObj())
                    derefObj();
                kindAndPointer = other.kindAndPointer;
                bits = other.bits;
                other.setKind(Value::Undefined);
            }
            return *this;
        }
    };

    struct IndexedProps : public Counted {
        u32 length;
        bool isString;
        union {
            i8 bytes[0];
            Value values[0];
        };

        PREVENT_COPYING(IndexedProps);
        PREVENT_MOVING(IndexedProps);

        inline ~IndexedProps() {
            if (!isString) for (u32 i = 0; i < length; i ++)
                values[i].~Value();
        }

        inline const_slice<i8> string() const {
            return { bytes, (iword)length };
        }

        inline const_slice<Value> items() const {
            return { values, (iword)length };
        }
    };

    struct KeyedProps : public Counted {
        map<Value, Value> fields;
    };

    inline void ref(IndexedProps* props) {
        if (props)
            props->count ++;
    }

    inline void deref(IndexedProps* props) {
        if (props) {
            if (!-- props->count)
                delete props;
        }
    }

    inline void ref(KeyedProps* props) {
        if (props)
            props->count ++;
    }

    inline void deref(KeyedProps* props) {
        if (props) {
            if (!-- props->count)
                delete props;
        }
    }

    inline Value boxInt(i64 i) {
        Value value;
        value.setKind(Value::Int);
        value.i = i;
        return value;
    }

    inline Value boxUnsigned(u64 u) {
        Value value;
        value.setKind(Value::Unsigned);
        value.u = u;
        return value;
    }

    inline Value boxFloat(f64 f) {
        Value value;
        value.setKind(Value::Float);
        value.f = f;
        return value;
    }

    inline Value boxError() {
        Value value;
        value.setKind(Value::Error);
        return value;
    }

    inline Value boxBool(bool b) {
        Value value;
        value.setKind(Value::Bool);
        value.bits = 0;
        value.b = b;
        return value;
    }

    inline Value boxChar(rune r) {
        Value value;
        value.setKind(Value::Char);
        value.bits = 0;
        value.ch = r.get();
        return value;
    }

    inline f64 toFloat(Value v) {
        auto vk = v.kind();
        if (vk == Value::Float)
            return v.f;
        if (vk == Value::Int)
            return v.i;
        if (vk == Value::Unsigned)
            return v.u;
        unreachable("Tried to materialize float value from non-float value ", v);
    }

    inline IndexedProps* makeIndices(u32 length) {
        i8* ptr = new i8[sizeof(IndexedProps) + sizeof(Value) * length];
        IndexedProps* props = (IndexedProps*)ptr;
        props->count = 0;
        props->length = length;
        props->isString = false;
        return props;
    }

    inline IndexedProps* makeStringIndices(u32 length) {
        i8* ptr = new i8[sizeof(IndexedProps) + length];
        IndexedProps* props = (IndexedProps*)(ptr + sizeof(i64));
        props->count = 0;
        props->length = length;
        props->isString = true;
        return props;
    }

    inline Value makeString(const_slice<i8> str) {
        IndexedProps* indices = makeStringIndices(str.size());
        memory::copy(indices->bytes, str.data(), str.size());
        return Value(Object { indices, nullptr });
    }

    inline KeyedProps* makeKeys() {
        i8* ptr = new i8[sizeof(KeyedProps)];
        KeyedProps* props = (KeyedProps*)(ptr + sizeof(i64));
        props->count = 0;
        return new (props) KeyedProps();
    }

    inline Value makeArray(const_slice<Value> values) {
        IndexedProps* indices = makeIndices(values.size());
        for (u32 i = 0; i < values.size(); i ++)
            new (indices->values + i) Value(values[i]);
        return Value(Object { indices, nullptr });
    }

    inline Value makeArrayWithLength(u32 length) {
        IndexedProps* indices = makeIndices(length);
        for (u32 i = 0; i < length; i ++)
            new (indices->values + i) Value();
        return Value(Object { indices, nullptr });
    }

    inline Value makeObject(const_slice<pair<Value, Value>> values) {
        KeyedProps* keys = makeKeys();
        for (auto pair : values)
            keys->fields.put(pair.first, pair.second);
        return Value(Object { nullptr, keys });
    }

    inline maybe<i64> getIndexInBounds(IndexedProps* props, Value idx) {
        if (idx.kind() == Value::Int && idx.i >= 0 && idx.i < props->length)
            return some<i64>(idx.i);
        if (idx.kind() == Value::Unsigned && idx.u < props->length)
            return some<i64>(idx.u);
        return none<i64>();
    }

    inline Value get(Value obj, Value key) {
        assert(obj.isObj());
        Object object = obj.getObj();
        if (object.indices && key.isAnyInt()) {
            if (auto idx = getIndexInBounds(object.indices, key)) {
                if (object.indices->isString)
                    return boxInt(object.indices->bytes[*idx]);
                else
                    return object.indices->values[*idx];
            }
        }
        if (object.keys) {
            auto it = object.keys->fields.find(key);
            if (it != object.keys->fields.end())
                return it->value;
        }
        return Value();
    }

    inline void set(Value obj, Value key, Value value) {
        assert(obj.isObj());
        Object object = obj.getObj();
        if (object.indices && key.isAnyInt()) {
            if (auto idx = getIndexInBounds(object.indices, key)) {
                if (object.indices->isString) {
                    if (value.kind() == Value::Int && fitsSigned<8>(value.i))
                        object.indices->bytes[*idx] = i8(value.i);
                    else if (value.kind() == Value::Unsigned && fitsUnsigned<8>(value.u))
                        object.indices->bytes[*idx] = u8(value.u);
                    else {
                        // Must be an out-of-bounds integer, or another type of
                        // value. Transition time!
                        IndexedProps* newProps = makeIndices(object.indices->length);
                        for (u32 i = 0; i < newProps->length; i ++)
                            newProps->values[i] = boxInt(object.indices->bytes[i]);
                        newProps->values[*idx] = value;
                        object.indices = newProps;
                        obj.setObj(object);
                    }
                } else
                    object.indices->values[*idx] = value;
                return;
            }
        }
        if (object.keys) {
            auto it = object.keys->fields.find(key);
            if (it != object.keys->fields.end()) {
                it->value = value;
                return;
            }
        }
    }

    inline bool operator==(const Value& a, const Value& b) {
        if (a.kind() != b.kind())
            return false;
        if (!a.isObj())
            return a.bits == b.bits;
        Object ao = a.getObj();
        Object bo = b.getObj();
        if (!!ao.indices != !!bo.indices)
            return false;
        if (!!ao.keys != !!bo.keys)
            return false;
        if (ao.indices) {
            if (ao.indices->length != bo.indices->length)
                return false;
            for (u32 i = 0; i < ao.indices->length; i ++) {
                Value ai = ao.indices->isString ? boxInt(ao.indices->bytes[i]) : ao.indices->values[i];
                Value bi = bo.indices->isString ? boxInt(bo.indices->bytes[i]) : bo.indices->values[i];
                if (!(ai == bi))
                    return false;
            }
        }
        if (ao.keys) {
            if (ao.keys->fields.size() != bo.keys->fields.size())
                return false;
            const auto& ak = ao.keys->fields, &bk = bo.keys->fields;
            for (const auto& [k, v] : ak) {
                auto it = bk.find(k);
                if (it == bk.end())
                    return false;
                if (!(v == it->value))
                    return false;
            }
        }
        return true;
    }

    inline u64 hash(const Value& v) {
        if (!v.isObj())
            return mixHash(intHash(v.kind()), intHash(v.bits));
        Object obj = v.getObj();
        auto indices = obj.indices;
        u64 ih = intHash(0);
        if (indices) {
            if (indices->isString)
                ih = raw_hash(indices->bytes, indices->length);
            else for (u32 i = 0; i < indices->length; i ++)
                ih = mixHash(ih, hash(indices->values[i]));
        }
        auto keys = obj.keys;
        u64 kh = intHash(0);
        if (keys) {
            for (const auto& [k, v] : keys->fields)
                kh = mixHash(kh, mixHash(hash(k), hash(v)));
        }
        return mixHash(ih, kh);
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const Value& value) {
        switch (value.kind()) {
            case Value::Undefined:
                return format(io, "undefined");
            case Value::Error:
                return format(io, "error");
            case Value::Int:
                return format(io, value.i);
            case Value::Unsigned:
                return format(io, value.u);
            case Value::Float:
                return format(io, value.f);
            case Value::Char:
                return format(io, rune(value.ch));
            case Value::Bool:
                return format(io, value.b);
            case Value::Obj: {
                auto obj = value.getObj();
                if (obj.indices && !obj.keys) {
                    if (obj.indices->isString)
                        return format(io, '"', obj.indices->string(), '"');
                    return format(io, ListFormat("[", ", ", "]", obj.indices->items()));
                } else if (obj.keys && !obj.indices) {
                    io = format(io, "{");
                    bool first = false;
                    for (const auto& [k, v] : obj.keys->fields) {
                        if (!first)
                            io = format(io, ", ");
                        first = false;
                        io = format(io, k, ": ", v);
                    }
                    return format(io, "}");
                } else if (obj.keys && obj.indices) {
                    io = format(io, "{");
                    bool first = false;
                    for (const auto& [k, v] : obj.keys->fields) {
                        if (!first)
                            io = format(io, ", ");
                        first = false;
                        io = format(io, k, ": ", v);
                    }
                    if (!first)
                        io = format(io, ", ");
                    if (obj.indices->isString)
                        io = format(io, '"', obj.indices->string(), '"');
                    else
                        io = format(io, ListFormat("[", ", ", "]", obj.indices->items()));

                    return format(io, "}");
                } else
                    return format(io, "{}");
            }
        }
    }
}

#endif