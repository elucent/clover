#include "clover/test/unit/helpers.h"

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_arithmetic_simple,
    auto instance = COMPILE_SUBST(R"(
$T add($T a, $T b):
    a + b
$T sub($T a, $T b):
    a - b
$T mul($T a, $T b):
    a * b
$T div($T a, $T b):
    a / b
$T rem($T a, $T b):
    a % b
$T plus($T a):
    +a
$T minus($T a):
    -a
)");
    auto exec = load(instance.artifact);
    auto add = lookup<type(type, type)>("add", exec);
    auto sub = lookup<type(type, type)>("sub", exec);
    auto mul = lookup<type(type, type)>("mul", exec);
    auto div = lookup<type(type, type)>("div", exec);
    auto rem = lookup<type(type, type)>("rem", exec);
    auto plus = lookup<type(type)>("plus", exec);
    auto minus = lookup<type(type)>("minus", exec);

    ASSERT_EQUAL(add(15, 27), 42);
    ASSERT_EQUAL(sub(60, 18), 42);
    ASSERT_EQUAL(mul(6, 7), 42);
    ASSERT_EQUAL(div(127, 3), 42);
    ASSERT_EQUAL(rem(102, 60), 42);
    ASSERT_EQUAL(plus(42), 42);
    ASSERT_EQUAL(minus(-42), 42);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_bitwise_simple,
    auto instance = COMPILE_SUBST(R"(
$T bitand($T a, $T b):
    a & b
$T bitor($T a, $T b):
    a | b
$T bitxor($T a, $T b):
    a ^ b
$T bitnot($T a):
    ~a
$T shl($T a, $T b):
    a << b
$T shr($T a, $T b):
    a >> b
$T rol($T a, $T b):
    a /< b
$T ror($T a, $T b):
    a /> b
)");
    auto exec = load(instance.artifact);
    auto band = lookup<type(type, type)>("bitand", exec);
    auto bor = lookup<type(type, type)>("bitor", exec);
    auto bxor = lookup<type(type, type)>("bitxor", exec);
    auto bnot = lookup<type(type)>("bitnot", exec);
    auto shl = lookup<type(type, type)>("shl", exec);
    auto shr = lookup<type(type, type)>("shr", exec);
    auto rol = lookup<type(type, type)>("rol", exec);
    auto ror = lookup<type(type, type)>("ror", exec);

    ASSERT_EQUAL(band(0b1110, 0b1001), 0b1000);
    ASSERT_EQUAL(bor(0b000101, 0b101100), 0b101101);
    ASSERT_EQUAL(bxor(0b1011, 0b1101), 0b0110);
    ASSERT_EQUAL(bnot(-1), 0);
    ASSERT_EQUAL(shl(5, 2), 20);
    ASSERT_EQUAL(shr(48, 3), 6);
    ASSERT_EQUAL(rol(7, 3), ::rol<type>(7, 3));
    ASSERT_EQUAL(ror(-42, 3), ::ror<type>(-42, 3));
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_compare_simple,
    auto instance = COMPILE_SUBST(R"(
bool less($T a, $T b):
    a < b
bool lequal($T a, $T b):
    a <= b
bool greater($T a, $T b):
    a > b
bool gequal($T a, $T b):
    a >= b
bool equal($T a, $T b):
    a == b
bool inequal($T a, $T b):
    a != b
)");
    auto exec = load(instance.artifact);
    auto less = lookup<bool(type, type)>("less", exec);
    auto lequal = lookup<bool(type, type)>("lequal", exec);
    auto greater = lookup<bool(type, type)>("greater", exec);
    auto gequal = lookup<bool(type, type)>("gequal", exec);
    auto equal = lookup<bool(type, type)>("equal", exec);
    auto inequal = lookup<bool(type, type)>("inequal", exec);

    ASSERT_EQUAL(less(43, 42), false);
    ASSERT_EQUAL(less(42, 43), true);
    ASSERT_EQUAL(lequal(42, 41), false);
    ASSERT_EQUAL(lequal(41, 42), true);
    ASSERT_EQUAL(greater(-1, 0), false);
    ASSERT_EQUAL(greater(-42, -43), true);
    ASSERT_EQUAL(gequal(-43, -42), false);
    ASSERT_EQUAL(gequal(-42, -42), true);
    ASSERT_EQUAL(equal(42, 43), false);
    ASSERT_EQUAL(equal(-42, -42), true);
    ASSERT_EQUAL(inequal(42, 42), false);
    ASSERT_EQUAL(inequal(-42, 42), true);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_compare_branch_simple,
    auto instance = COMPILE_SUBST(R"(
bool less($T a, $T b):
    true if a < b else false
bool lequal($T a, $T b):
    true if a <= b else false
bool greater($T a, $T b):
    true if a > b else false
bool gequal($T a, $T b):
    true if a >= b else false
bool equal($T a, $T b):
    true if a == b else false
bool inequal($T a, $T b):
    true if a != b else false
)");
    auto exec = load(instance.artifact);
    auto less = lookup<bool(type, type)>("less", exec);
    auto lequal = lookup<bool(type, type)>("lequal", exec);
    auto greater = lookup<bool(type, type)>("greater", exec);
    auto gequal = lookup<bool(type, type)>("gequal", exec);
    auto equal = lookup<bool(type, type)>("equal", exec);
    auto inequal = lookup<bool(type, type)>("inequal", exec);

    ASSERT_EQUAL(less(43, 42), false);
    ASSERT_EQUAL(less(42, 43), true);
    ASSERT_EQUAL(lequal(42, 41), false);
    ASSERT_EQUAL(lequal(41, 42), true);
    ASSERT_EQUAL(greater(-1, 0), false);
    ASSERT_EQUAL(greater(-42, -43), true);
    ASSERT_EQUAL(gequal(-43, -42), false);
    ASSERT_EQUAL(gequal(-42, -42), true);
    ASSERT_EQUAL(equal(42, 43), false);
    ASSERT_EQUAL(equal(-42, -42), true);
    ASSERT_EQUAL(inequal(42, 42), false);
    ASSERT_EQUAL(inequal(-42, 42), true);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_global_scalar,
    auto instance = COMPILE_SUBST(R"(
$T global: 42

$T get_global():
    return global

void set_global($T val):
    global = val

void inc_global():
    global = global + 1

$T* addr_global():
    return &global
)");
    auto exec = load(instance.artifact);
    auto get_global = lookup<i64()>("get_global", exec);
    auto set_global = lookup<void(type)>("set_global", exec);
    auto inc_global = lookup<void()>("inc_global", exec);
    auto addr_global = lookup<type*()>("addr_global", exec);

    ASSERT_EQUAL(get_global(), 42);
    set_global(43);
    ASSERT_EQUAL(get_global(), 43);
    inc_global();
    ASSERT_EQUAL(get_global(), 44);
    type* ptr = addr_global();
    ASSERT_EQUAL(*ptr, 44);
    (*ptr) ++;
    ASSERT_EQUAL(get_global(), 45);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_global_array,
    auto instance = COMPILE_SUBST(R"(
$T[7] numbers: [1, 2, 3, 4, 5, 6, 7]

$T get_number(i32 i):
    return numbers[i]
void set_number(i32 i, $T n):
    numbers[i] = n
$T* addr_number(i32 i):
    return &numbers[i]
)");

    auto exec = load(instance.artifact);
    auto get_number = lookup<i64(i32)>("get_number", exec);
    auto set_number = lookup<void(i32, type)>("set_number", exec);
    auto addr_number = lookup<type*(i32)>("addr_number", exec);

    for (u32 i = 0; i < 7; i ++)
        set_number(i, get_number(i) + 1);
    for (u32 i = 0; i < 7; i ++)
        (*addr_number(i)) += 1;
    type sum = 0;
    for (u32 i = 0; i < 7; i ++)
        sum += get_number(i);
    ASSERT_EQUAL(sum, 42);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_global_slice,
    auto instance = COMPILE_SUBST(R"(
$T[] numbers: [1, 2, 3, 4, 5, 6, 7]

$T get_number(i32 i):
    return numbers[i]
void set_number(i32 i, $T n):
    numbers[i] = n
$T[] sub_slice(i32 i, i32 j):
    return numbers[i:j]
)");

    auto exec = load(instance.artifact);
    auto get_number = lookup<i64(i32)>("get_number", exec);
    auto set_number = lookup<void(i32, type)>("set_number", exec);
    auto sub_slice = lookup<slice<type>(i32, i32)>("sub_slice", exec);

    for (u32 i = 0; i < 7; i ++) {
        ASSERT_EQUAL(get_number(i), i + 1);
        set_number(i, get_number(i) + 1);
    }

    auto first_half = sub_slice(0, 4);
    ASSERT_EQUAL(first_half.size(), 4);
    for (u32 i = 0; i < first_half.size(); i ++)
        first_half[i] ++;

    auto second_half = sub_slice(4, 7);
    ASSERT_EQUAL(second_half.size(), 3);
    for (u32 i = 0; i < second_half.size(); i ++)
        second_half[i] ++;

    type sum = 0;
    auto full_slice = sub_slice(0, 7);
    for (u32 i = 0; i < full_slice.size(); i ++)
        sum += full_slice[i];
    ASSERT_EQUAL(sum, 42);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_arith_assignment,
    auto instance = COMPILE_SUBST(R"(
void add_eq($T* x, $T y):
    *x += y
void sub_eq($T* x, $T y):
    *x -= y
void mul_eq($T* x, $T y):
    *x *= y
void div_eq($T* x, $T y):
    *x /= y
void rem_eq($T* x, $T y):
    *x %= y
)");
    auto exec = load(instance.artifact);
    auto add_eq = lookup<void(type*, type)>("add_eq", exec);
    auto sub_eq = lookup<void(type*, type)>("sub_eq", exec);
    auto mul_eq = lookup<void(type*, type)>("mul_eq", exec);
    auto div_eq = lookup<void(type*, type)>("div_eq", exec);
    auto rem_eq = lookup<void(type*, type)>("rem_eq", exec);

    type val = 42;
    add_eq(&val, 1);
    ASSERT_EQUAL(val, 43);

    sub_eq(&val, 1);
    ASSERT_EQUAL(val, 42);

    mul_eq(&val, 2);
    ASSERT_EQUAL(val, 84);

    div_eq(&val, 3);
    ASSERT_EQUAL(val, 28);

    rem_eq(&val, 5);
    ASSERT_EQUAL(val, 3);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_compound_assignment_local,
    auto instance = COMPILE_SUBST(R"(
$T add_eq($T x, $T y):
    x += y
    return x
$T sub_eq($T x, $T y):
    x -= y
    return x
$T mul_eq($T x, $T y):
    x *= y
    return x
$T div_eq($T x, $T y):
    x /= y
    return x
$T rem_eq($T x, $T y):
    x %= y
    return x
)");
    auto exec = load(instance.artifact);
    auto add_eq = lookup<type(type, type)>("add_eq", exec);
    auto sub_eq = lookup<type(type, type)>("sub_eq", exec);
    auto mul_eq = lookup<type(type, type)>("mul_eq", exec);
    auto div_eq = lookup<type(type, type)>("div_eq", exec);
    auto rem_eq = lookup<type(type, type)>("rem_eq", exec);

    ASSERT_EQUAL(add_eq(6, 7), 13);
    ASSERT_EQUAL(sub_eq(13, 6), 7);
    ASSERT_EQUAL(mul_eq(6, 7), 42);
    ASSERT_EQUAL(div_eq(42, 6), 7);
    ASSERT_EQUAL(rem_eq(42, 5), 2);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_bitwise_assignment,
    auto instance = COMPILE_SUBST(R"(
void bitand_eq($T* x, $T y):
    *x &= y
void bitor_eq($T* x, $T y):
    *x |= y
void bitxor_eq($T* x, $T y):
    *x ^= y
void bitshl_eq($T* x, $T y):
    *x <<= y
void bitshr_eq($T* x, $T y):
    *x >>= y
void bitrol_eq($T* x, $T y):
    *x /<= y
void bitror_eq($T* x, $T y):
    *x />= y
)");
    auto exec = load(instance.artifact);
    auto bitand_eq = lookup<void(type*, type)>("bitand_eq", exec);
    auto bitor_eq = lookup<void(type*, type)>("bitor_eq", exec);
    auto bitxor_eq = lookup<void(type*, type)>("bitxor_eq", exec);
    auto bitshl_eq = lookup<void(type*, type)>("bitshl_eq", exec);
    auto bitshr_eq = lookup<void(type*, type)>("bitshr_eq", exec);
    auto bitrol_eq = lookup<void(type*, type)>("bitrol_eq", exec);
    auto bitror_eq = lookup<void(type*, type)>("bitror_eq", exec);

    type val = 0b1010101;
    bitand_eq(&val, 0b11111);
    ASSERT_EQUAL(val, 0b10101);

    bitor_eq(&val, 0b00010);
    ASSERT_EQUAL(val, 0b10111);

    bitxor_eq(&val, 0b01110);
    ASSERT_EQUAL(val, 0b11001);

    bitshl_eq(&val, 2);
    ASSERT_EQUAL(val, 0b01100100);

    bitshr_eq(&val, 3);
    ASSERT_EQUAL(val, 0b01100);

    bitrol_eq(&val, 7);
    bitror_eq(&val, 7);
    ASSERT_EQUAL(val, 0b01100);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_incr_decr,
    auto instance = COMPILE_SUBST(R"(
$T pre_incr($T* x):
    return ++ *x
$T post_incr($T* x):
    return *x ++
$T pre_decr($T* x):
    return -- *x
$T post_decr($T* x):
    return *x --
)");
    auto exec = load(instance.artifact);
    auto pre_incr = lookup<type(type*)>("pre_incr", exec);
    auto post_incr = lookup<type(type*)>("post_incr", exec);
    auto pre_decr = lookup<type(type*)>("pre_decr", exec);
    auto post_decr = lookup<type(type*)>("post_decr", exec);

    type val = 42;
    ASSERT_EQUAL(pre_incr(&val), 43);
    ASSERT_EQUAL(val, 43);

    ASSERT_EQUAL(post_incr(&val), 43);
    ASSERT_EQUAL(val, 44);

    ASSERT_EQUAL(pre_decr(&val), 43);
    ASSERT_EQUAL(val, 43);

    ASSERT_EQUAL(post_decr(&val), 43);
    ASSERT_EQUAL(val, 42);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_incr_decr_local,
    auto instance = COMPILE_SUBST(R"(
$T pre_incr($T x):
    return ++ x
$T post_incr($T x):
    return x ++
$T pre_decr($T x):
    return -- x
$T post_decr($T x):
    return x --
)");
    auto exec = load(instance.artifact);
    auto pre_incr = lookup<type(type)>("pre_incr", exec);
    auto post_incr = lookup<type(type)>("post_incr", exec);
    auto pre_decr = lookup<type(type)>("pre_decr", exec);
    auto post_decr = lookup<type(type)>("post_decr", exec);

    ASSERT_EQUAL(pre_incr(42), 43);
    ASSERT_EQUAL(post_incr(42), 42);
    ASSERT_EQUAL(pre_decr(43), 42);
    ASSERT_EQUAL(post_decr(43), 43);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_if_else_with_result,
    auto instance = COMPILE_SUBST(R"(
$T pick($T x, $T y, bool b):
    return x if b else y

$T pick4($T a, $T b, $T c, $T d, bool cond1, bool cond2):
    return (a if cond2 else b) if cond1 else (c if cond2 else d)
)");

    auto exec = load(instance.artifact);
    auto pick = lookup<type(type, type, bool)>("pick", exec);
    auto pick4 = lookup<type(type, type, type, type, bool, bool)>("pick4", exec);

    ASSERT_EQUAL(pick(42, 43, true), 42);
    ASSERT_EQUAL(pick(42, 43, false), 43);

    ASSERT_EQUAL(pick4(42, 43, 44, 45, true, true), 42);
    ASSERT_EQUAL(pick4(42, 43, 44, 45, true, false), 43);
    ASSERT_EQUAL(pick4(42, 43, 44, 45, false, true), 44);
    ASSERT_EQUAL(pick4(42, 43, 44, 45, false, false), 45);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_exp,
    auto instance = COMPILE_SUBST(R"(
$T square($T x):
    x ** 2

$T pow($T x, $T p):
    x ** p

$T pow_eq($T x, $T p):
    x **= p
    return x
)");

    auto exec = load(instance.artifact);
    auto square = lookup<type(type)>("square", exec);
    auto pow = lookup<type(type, type)>("pow", exec);
    auto pow_eq = lookup<type(type, type)>("pow_eq", exec);

    ASSERT_EQUAL(square(2), 4);
    ASSERT_EQUAL(square(9), 81);
    ASSERT_EQUAL(square(-8), 64);

    ASSERT_EQUAL(pow(-3, 3), -27);
    ASSERT_EQUAL(pow(5, 3), 125);

    ASSERT_EQUAL(pow_eq(-3, 3), -27);
    ASSERT_EQUAL(pow_eq(5, 3), 125);
)

FOR_EACH_UINT(DEFINE_CODEGEN_TEST, codegen_exp,
    auto instance = COMPILE_SUBST(R"(
$T square($T x):
    x ** 2

$T pow($T x, $T p):
    x ** p

$T pow_eq($T x, $T p):
    x **= p
    return x
)");

    auto exec = load(instance.artifact);
    auto square = lookup<type(type)>("square", exec);
    auto pow = lookup<type(type, type)>("pow", exec);
    auto pow_eq = lookup<type(type, type)>("pow_eq", exec);

    ASSERT_EQUAL(square(2), 4);
    ASSERT_EQUAL(square(9), 81);
    ASSERT_EQUAL(square(12), 144);

    ASSERT_EQUAL(pow(3, 3), 27);
    ASSERT_EQUAL(pow(6, 3), 216);

    ASSERT_EQUAL(pow_eq(3, 3), 27);
    ASSERT_EQUAL(pow_eq(6, 3), 216);
)

FOR_EACH_FLOAT(DEFINE_CODEGEN_TEST, codegen_exp,
    auto instance = COMPILE_SUBST(R"(
$T square($T x):
    x ** 2

$T pow($T x, $T p):
    x ** p

$T pow_eq($T x, $T p):
    x **= p
    return x
)");

    auto exec = load(instance.artifact);
    auto square = lookup<type(type)>("square", exec);
    auto pow = lookup<type(type, type)>("pow", exec);
    auto pow_eq = lookup<type(type, type)>("pow_eq", exec);

    ASSERT_FLOAT_EQUAL(square(2.0), 4.0, EPSILON);
    ASSERT_FLOAT_EQUAL(square(9.0), 81.0, EPSILON);
    ASSERT_FLOAT_EQUAL(square(0.5), 0.25, EPSILON);

    ASSERT_FLOAT_EQUAL(pow(3.0, 3.0), 27.0, EPSILON);
    ASSERT_FLOAT_EQUAL(pow(144.0, 0.5), 12.0, EPSILON);

    ASSERT_FLOAT_EQUAL(pow_eq(144.0, 0.5), 12.0, EPSILON);
    ASSERT_FLOAT_EQUAL(pow_eq(3.0, 3.0), 27.0, EPSILON);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_new,
    auto instance = COMPILE_SUBST(R"(
own $T* makeInt($T x):
    new x

type Pair:
    $T x, y
own Pair* makePair($T x, $T y):
    new Pair(x, y)
)");

    auto exec = load(instance.artifact);
    auto makeInt = lookup<type*(type)>("makeInt", exec);
    auto makePair = lookup<pair<type, type>*(type, type)>("makePair", exec);

    auto* i = makeInt(42);
    ASSERT_EQUAL(*i, 42);
    delete i;

    auto* p = makePair(42, 43);
    ASSERT_EQUAL(p->first, 42);
    ASSERT_EQUAL(p->second, 43);
    delete p;
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_new_array,
    auto instance = COMPILE_SUBST(R"(
own $T[] makeNumbers($T n):
    var nums: new $T[n]
    var i: 0
    while i < |nums|:
        nums[i] = i
        i ++
    return own $T[](nums)
)");

    auto exec = load(instance.artifact);
    auto makeNumbers = lookup<slice<type>(type)>("makeNumbers", exec);

    auto a = makeNumbers(1);
    ASSERT_EQUAL(a.size(), 1);
    ASSERT_EQUAL(a[0], 0);
    delete a.data();

    auto b = makeNumbers(8);
    ASSERT_EQUAL(b.size(), 8);
    for (u32 i = 0; i < 8; i ++)
        ASSERT_EQUAL(b[i], i);
    delete b.data();

    auto c = makeNumbers(100);
    ASSERT_EQUAL(c.size(), 100);
    for (u32 i = 0; i < 100; i ++)
        ASSERT_EQUAL(c[i], i);
    delete c.data();
)

TEST(codegen_call_overload) {
    auto instance = COMPILE(R"(
i32 foo(i32 x):
    x * 2
i32 foo(i32[] x):
    x[1]

i32[3] arr: [1, 2, 3]
i32 bar():
    arr.foo().foo()
)");

    auto exec = load(instance.artifact);
    auto bar = lookup<i64()>("bar()i32", exec);
    ASSERT_EQUAL(bar(), 4);
}

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_local_array,
    auto instance = COMPILE_SUBST(R"(
$T[8] makeArray($T v):
    $T[8] arr
    arr[i] = v for i < 8
    return arr

$T accessArray($T v):
    var arr: makeArray(v)
    return arr[0] + arr[7]
)");

    auto exec = load(instance.artifact);
    auto accessArray = lookup<type(type)>("accessArray", exec);
    ASSERT_EQUAL(accessArray(2), 4);
)

TEST(codegen_reference_constant) {
    auto instance = COMPILE(R"(
i32 deref(i32* ptr):
    *ptr

i32 modify(i32* ptr):
    *ptr = 43
    *ptr

i32 test():
    deref(&42) + modify(&42)
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 85);
}

TEST(codegen_sizeof) {
    auto instance = COMPILE(R"(
type Foo:
    i32 a, b
type Bar:
    i32 c
type Baz:
    f64 f
    i32 d

i8[64] array: uninit

i32* getA():
    var foo: &array[0] as Foo*
    return &foo.a

i32* getB():
    var foo: &array[0] as Foo*
    return &foo.b

i32* getC():
    var bar: &array[|Foo|] as Bar*
    return &bar.c

i32* getD():
    var baz: &array[|Foo| + |Bar|] as Baz*
    return &baz.d
)");

    auto exec = load(instance.artifact);
    auto getA = lookup<i32*()>("getA()i32*", exec);
    auto getB = lookup<i32*()>("getB()i32*", exec);
    auto getC = lookup<i32*()>("getC()i32*", exec);
    auto getD = lookup<i32*()>("getD()i32*", exec);

    *getA() = 1;
    *getB() = 2;
    *getC() = 3;
    *getD() = 4;

    ASSERT_EQUAL(*getA() + *getB() + *getC() + *getD(), 10);
}

TEST(codegen_namespaced_function) {
    auto instance = COMPILE(R"(
in A:
    fun foo(): 14

in A.B:
    fun bar(): 14 + A.foo()

in A.B.C:
    i32 baz(): 14 + A.B.bar()
)");

    auto exec = load(instance.artifact);
    auto baz = lookup<i32()>("A.B.C.baz()i32", exec);
    ASSERT_EQUAL(baz(), 42);
}

