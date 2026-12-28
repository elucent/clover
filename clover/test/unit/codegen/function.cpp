#include "clover/test/unit/helpers.h"


TEST(codegen_call_indirect_generic_splat) {
    auto instance = COMPILE(R"(
fun add(x, y):
    x + y

i32 test():
    var tup: (1, 2)
    var f: add
    return f(tup...)
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 3);
}

TEST(codegen_call_variadic_on_literals) {
    auto instance = COMPILE(R"(
fun sum(args...):
    var total: 0
    for arg in args:
        total += arg
    return total

i32 test():
    return sum(1, 2, 3, 4, 5)
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 15);
}

TEST(codegen_call_indirect_variadic) {
    auto instance = COMPILE(R"(
fun sum(args...):
    var total: 0
    for arg in args:
        total += arg
    return total

i32 test():
    var f: sum
    var tup: (1, 2, 3)
    return f(0, tup..., 4, 5)
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 15);
}

TEST(codegen_call_indirect_variadic_closure) {
    auto instance = COMPILE(R"(
fun sum_scaled(multiplier):
    fun sum(args...):
        var total: 0
        for arg in args:
            total += arg * multiplier
        return total
    return sum

fun fixed(a, b, c, d, e):
    42

i32 test(bool is_fixed):
    var f: fixed if is_fixed else sum_scaled(2)
    var tup: (2, 3)
    return f(1, tup..., 4, 5)
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32(bool)>("test(bool)i32", exec);
    ASSERT_EQUAL(test(false), 30);
    ASSERT_EQUAL(test(true), 42);
}

TEST(codegen_double_capture) {
    auto instance = COMPILE(R"(
fun tripleadder(x):
    fun doubleadder(y):
        fun adder(z):
            x + y + z
        return adder
    return doubleadder

i32 test1():
    return tripleadder(1)(2)(3)
)");

    auto exec = load(instance.artifact);
    auto test1 = lookup<i32()>("test1()i32", exec);
    ASSERT_EQUAL(test1(), 6);
}

TEST(codegen_single_capture_byref) {
    auto instance = COMPILE(R"(
i32 test():
    var count: 0
    fun bar(i32 i):
        count += i
    bar(1)
    bar(2)
    bar(3)
    return count
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 6);
}

TEST(codegen_double_capture_byref) {
    auto instance = COMPILE(R"(
# byref to byref
i32 test1():
    var x: 21
    fun foo():
        fun bar():
            x += 21
        return bar
    foo()()
    return x

# byref to byval
fun helper(i32 x):
    fun baz():
        x += 10
        fun quux():
            return x + 11
        return quux
    return baz()

i32 test2():
    var f: helper(21)
    return f()
)");

    auto exec = load(instance.artifact);
    auto test1 = lookup<i32()>("test1()i32", exec);
    ASSERT_EQUAL(test1(), 42);

    auto test2 = lookup<i32()>("test2()i32", exec);
    ASSERT_EQUAL(test2(), 42);
}

TEST(codegen_capture_aggregates) {
    auto instance = COMPILE(R"(
i32 test1():
    var arr: [1, 2, 3]
    fun broadcast(x):
        arr[i] += x for i < 3
    broadcast(3)
    return arr[0] + arr[1] + arr[2] # 4 + 5 + 6 = 15

type Vec3:
    i32 x, y, z

i32 test2():
    var vec: Vec3(1, 2, 3)
    fun broadcast(x):
        vec.x += x
        vec.y += x
        vec.z += x
    broadcast(3)
    return vec.x + vec.y + vec.z
)");

    auto exec = load(instance.artifact);
    auto test1 = lookup<i32()>("test1()i32", exec);
    ASSERT_EQUAL(test1(), 15);

    auto test2 = lookup<i32()>("test2()i32", exec);
    ASSERT_EQUAL(test2(), 15);
}

TEST(codegen_coroutine_fold) {
    auto instance = COMPILE(R"(
fun fold(xs, i, f):
    fun g(x):
        var acc: i
        while true:
            acc = f(acc, x)
            yield acc
    var result
    result = g(x) for x in xs
    return result

i32 test():
    return [1, 2, 3, 4].fold(1, ? * ?)
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 24);
}

TEST(codegen_coroutine_rolling_map) {
    auto instance = COMPILE(R"(
fun rolling(i, f):
    fun g(x):
        var acc: i
        while true:
            acc = f(acc, x)
            yield acc
    return g

fun map(type T, T[] xs, f):
    fun inner():
        yield f(x) for x in xs
    return inner

i32 test():
    var sum: 0
    for x in [1, 2, 3, 4].map(rolling(1, ? * ?)):
        sum += x
    return sum # 1 + 2 + 6 + 24 = 33
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 33);
}
