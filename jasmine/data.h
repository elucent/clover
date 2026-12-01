#ifndef JASMINE_DATA_H
#define JASMINE_DATA_H

#include "rt/def.h"
#include "jasmine/const.h"
#include "jasmine/type.h"

namespace jasmine {
    using ValueIndex = i32;

    struct Value {
        enum Kind : u32 {
            I8, I16, I32, I64,
            Ptr, F32, F64,
            Func, Static, Data,
            Array, Struct, Union
        };

        union {
            struct { Kind kind : 4; u32 isInline : 1; i32 payload : 27; };
            struct { u32 : 4; ValueIndex ref : 28; };
            struct { u32 : 4; Symbol sym : 28; };
            struct { u32 : 4; u32 isSpecialized : 1; TypeIndex type : 27; };
            u32 bits;
        };

        inline bool isRef() const {
            return kind == Array || kind == Struct;
        }

        inline i64 intValue(ConstantTable* constants) const {
            return isInline ? payload : (*constants)[payload].i;
        }

        inline f32 f32Value(ConstantTable* constants) const {
            return isInline ? bitcast<f32>(u32(payload) << 5) : (*constants)[payload].f;
        }

        inline f64 f64Value(ConstantTable* constants) const {
            return isInline ? bitcast<f64>(u64(payload) << 37) : (*constants)[payload].d;
        }
    };

    static_assert(sizeof(Value) == 4);

    struct ValueTable {
        Module* mod;
        ConstantTable* constants;
        vec<Value, 32> words;
        vec<u32, 16> values;
        map<Symbol, TypeIndex> staticUninitDefs;
        map<Symbol, Value> staticDefs, dataDefs;

        ValueTable(Module* mod_in);

        template<typename T>
        inline Value makeInt(TypeKind type, T t) const {
            Value word;
            if (type == PTR || type == REF)
                word.kind = Value::Kind(~PTR);
            else
                word.kind = Value::Kind(Value::I8 + ~type % 4);
            if (fitsSigned<27>(i64(t))) {
                word.isInline = 1;
                word.payload = i32(i64(t));
            } else {
                auto idx = constants->intern(Constant::Int(i64(t)));
                word.isInline = 0;
                word.payload = idx;
            }
            return word;
        }

        inline Value makeF32(f32 f) const {
            u32 asInt = bitcast<u32>(f);
            Value word;
            word.kind = Value::F32;
            if (!(asInt & 0x1f)) {
                word.isInline = 1;
                word.payload = i32(asInt >> 5);
            } else {
                auto idx = constants->intern(Constant::F32(f));
                word.isInline = 0;
                word.payload = idx;
            }
            return word;
        }

        inline Value makeF64(f64 f) const {
            u64 asInt = bitcast<u64>(f);
            Value word;
            word.kind = Value::F64;
            if (!(asInt & 0x1fffffffffull)) {
                word.isInline = 1;
                word.payload = i32(asInt >> 37);
            } else {
                auto idx = constants->intern(Constant::F64(f));
                word.isInline = 0;
                word.payload = idx;
            }
            return word;
        }

        inline Value makeFuncref(Symbol sym) const {
            Value word;
            word.kind = Value::Func;
            word.sym = sym;
            return word;
        }

        inline Value makeDataref(Symbol sym) const {
            Value word;
            word.kind = Value::Data;
            word.sym = sym;
            return word;
        }

        inline Value makeStaticref(Symbol sym) const {
            Value word;
            word.kind = Value::Static;
            word.sym = sym;
            return word;
        }

        void defStatic(Symbol sym, Value word);
        void defStaticUninit(Symbol sym, TypeIndex type);
        void defData(Symbol sym, Value word);

        const_slice<i8> moduleName() const;
        const_slice<i8> str(Symbol sym) const;

        Value makeI8Array(TypeIndex type, const_slice<i8> data);
        Value makeI16Array(TypeIndex type, const_slice<i16> data);
        Value makeI32Array(TypeIndex type, const_slice<i32> data);
        Value makeI64Array(TypeIndex type, const_slice<i64> data);
        Value makeF32Array(TypeIndex type, const_slice<f32> data);
        Value makeF64Array(TypeIndex type, const_slice<f64> data);
        Value makeValueArray(TypeIndex type, const_slice<Value> data);

        Value makeStruct(TypeIndex type, const_slice<Value> data);
        Value makeUnion(TypeIndex type, Value member);

    private:
        template<typename T>
        Value makeArray(TypeIndex type, const_slice<T> data);
    };

    struct ValueLogger {
        const ValueTable& table;
        Value value;
    };

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const ValueLogger& vl) {
        switch (vl.value.kind) {
            case Value::I8:
                return format(io, "(i8)", vl.value.intValue(vl.table.constants));
            case Value::I16:
                return format(io, "(i16)", vl.value.intValue(vl.table.constants));
            case Value::I32:
                return format(io, "(i32)", vl.value.intValue(vl.table.constants));
            case Value::I64:
                return format(io, "(i64)", vl.value.intValue(vl.table.constants));
            case Value::Ptr:
                return format(io, "(ptr)", vl.value.intValue(vl.table.constants));
            case Value::F32:
                return format(io, "(f32)", vl.value.f32Value(vl.table.constants));
            case Value::F64:
                return format(io, "(f64)", vl.value.f64Value(vl.table.constants));
            case Value::Func:
                return format(io, "func:", vl.table.str(vl.value.sym));
            case Value::Static:
                return format(io, "static:", vl.table.str(vl.value.sym));
            case Value::Data:
                return format(io, "data:", vl.table.str(vl.value.sym));
            case Value::Array: {
                const Value* data = &vl.table.words[vl.value.ref] + 1;
                const auto& arrayType = typeContext(vl.table.mod)[data[-1].type];

                io = format(io, '[');
                if (arrayType.elementType() < 0 && data[-1].isSpecialized) switch (arrayType.elementType()) {
                    case I8:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(i8)", (((i8*)data)[i]));
                        break;
                    case U8:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(u8)", (((u8*)data)[i]));
                        break;
                    case I16:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(i16)", (((i16*)data)[i]));
                        break;
                    case U16:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(u16)", (((u16*)data)[i]));
                        break;
                    case I32:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(i32)", (((i32*)data)[i]));
                        break;
                    case U32:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(u32)", (((u32*)data)[i]));
                        break;
                    case F32:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(f32)", (((f32*)data)[i]));
                        break;
                    case I64:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(i64)", (((i64*)data)[i]));
                        break;
                    case U64:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(u64)", (((u64*)data)[i]));
                        break;
                    case F64:
                        for (u32 i = 0; i < arrayType.length(); i ++)
                            io = format(io, i > 0 ? ", " : "", "(f64)", (((f64*)data)[i]));
                        break;
                    default:
                        unreachable("Unexpected array element type when logging data value.");
                } else for (u32 i = 0; i < arrayType.length(); i ++)
                    io = format(io, i > 0 ? ", " : "", ValueLogger { vl.table, data[i] });
                return format(io, ']');
            }
            case Value::Struct: {
                const Value* data = &vl.table.words[vl.value.ref] + 1;
                const auto& structType = typeContext(vl.table.mod)[data[-1].type];
                io = format(io, '{');
                for (u32 i = 0; i < structType.fieldCount; i ++)
                    io = format(io, i > 0 ? ", " : "", ValueLogger { vl.table, data[i] });
                return format(io, '}');
            }
            case Value::Union: {
                Value child = vl.table.words[vl.value.ref + 1];
                return format(io, '(', TypeLogger { typeContext(vl.table.mod), vl.table.words[vl.value.ref].type }, ")", ValueLogger { vl.table, child });
            }
        }
    }

    template<typename IO, typename Format = Formatter<IO>>
    inline IO format_impl(IO io, const ValueTable& table) {
        io = format(io, "=== Data definitions for module ", table.moduleName(), " ===\n\n");
        for (const auto& [k, v] : table.dataDefs)
            io = format(io, "data ", table.str(k), " = ", ValueLogger { table, v }, '\n');
        for (const auto& [k, v] : table.staticDefs)
            io = format(io, "static ", table.str(k), " = ", ValueLogger { table, v }, '\n');
        for (const auto& [k, v] : table.staticUninitDefs)
            io = format(io, "static ", table.str(k), " = uninit ", TypeLogger { typeContext(table.mod), v }, '\n');
        return io;
    }
}

#endif