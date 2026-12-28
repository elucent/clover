#include "clover/test/unit/helpers.h"

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_loop_break,
    auto instance = COMPILE_SUBST(R"(
$T break_always():
    var i: 0
    while i < 10:
        i = i + 1
        break
    return i

$T break_conditionally($T cond):
    var result: 0
    while result < 42:
        if cond == 0:
            result = 43
            break
        result = result + 1
    return result

$T break_both_branches($T cond):
    var result: 0
    while true:
        if cond == 0:
            result = 42
            break
        else:
            result = 43
            break
    return result

$T break_nested_loop():
    var result: 0
    until false:
        break if result >= 42
        while true:
            break if result > 20
            until false:
                break if result > 10
                result = result + 1
            result = result + 1
        result = result + 1
    return result
)");

    auto exec = load(instance.artifact);
    auto break_always = lookup<type()>("break_always", exec);
    auto break_conditionally = lookup<type(type)>("break_conditionally", exec);
    auto break_both_branches = lookup<type(type)>("break_both_branches", exec);
    auto break_nested_loop = lookup<type()>("break_nested_loop", exec);

    ASSERT_EQUAL(break_always(), 1);
    ASSERT_EQUAL(break_conditionally(0), 43);
    ASSERT_EQUAL(break_conditionally(1), 42);
    ASSERT_EQUAL(break_both_branches(0), 42);
    ASSERT_EQUAL(break_both_branches(1), 43);
    ASSERT_EQUAL(break_nested_loop(), 42);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_loop_forwards_backwards,
    auto instance = COMPILE_SUBST(R"(
$T while_forward($T i, $T n):
    $T result: 0
    while i < n:
        i = i + 1
        result = result + i
    return result

$T while_backward($T i, $T n):
    $T result: 0
    while i >= n:
        result = result + i
        i = i - 1
    return result

$T until_forward($T i, $T n):
    $T result: 0
    until i >= n:
        i = i + 1
        result = result + i
    return result

$T until_backward($T i, $T n):
    $T result: 0
    until i < n:
        result = result + i
        i = i - 1
    return result
)");
    auto exec = load(instance.artifact);
    auto while_forward = lookup<type(type, type)>("while_forward", exec);
    auto while_backward = lookup<type(type, type)>("while_backward", exec);
    auto until_forward = lookup<type(type, type)>("until_forward", exec);
    auto until_backward = lookup<type(type, type)>("until_backward", exec);
    ASSERT_EQUAL(while_forward(0, 10), 55);
    ASSERT_EQUAL(while_backward(10, 0), 55);
    ASSERT_EQUAL(until_forward(0, 10), 55);
    ASSERT_EQUAL(until_backward(10, 0), 55);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_hailstone_two_ways,
    auto instance = COMPILE_SUBST(R"(
$T hail_iter($T x):
    while x != 1:
        if x % 2 == 0:
            x /= 2
        else:
            x = 3x + 1
    return x

$T hail_rec($T x):
    return x if x == 1
    return hail_rec(x / 2) if x % 2 == 0
    return hail_rec(3x + 1)
)");
    auto exec = load(instance.artifact);
    auto hail_iter = lookup<type(type)>("hail_iter", exec);
    auto hail_rec = lookup<type(type)>("hail_rec", exec);

    ASSERT_EQUAL(hail_iter(8), 1);
    ASSERT_EQUAL(hail_rec(8), 1);
    ASSERT_EQUAL(hail_iter(11), 1);
    ASSERT_EQUAL(hail_rec(11), 1);
    ASSERT_EQUAL(hail_iter(37), 1);
    ASSERT_EQUAL(hail_rec(37), 1);
)

TEST(codegen_for_loop) {
    auto instance = COMPILE(R"(
var nums: [1, 2, 3, 4, 5, 6, 7, 8]
for i < |nums|, |nums| > j until j <= i:
    var t: nums[i]
    nums[i] = nums[j]
    nums[j] = t
)");
}

TEST(codegen_multiple_binding_group) {
    auto instance = COMPILE(R"(
void reverse(i32[] xs):
    for i < (|xs| / 2), |xs| > j > (|xs| / 2):
        i32 temp: xs[i]
        xs[i] = xs[j]
        xs[j] = temp

i32 dot(i32[] a, i32[] b):
    var sum: 0
    for i in a, j in b:
        sum += i * j
    return sum
)");

    auto exec = load(instance.artifact);
    auto reverse = lookup<void(const_slice<i32>)>("reverse(i32[])void", exec);
    array<i32, 5> nums;
    for (auto i = 0; i < 5; i ++)
        nums[i] = 5 - i;

    reverse(nums);
    for (auto i = 0; i < 5; i ++)
        ASSERT_EQUAL(i + 1, nums[i]);

    auto dot = lookup<i32(const_slice<i32>, const_slice<i32>)>("dot(i32[],i32[])i32", exec);
    array<i32, 3> xAxis, yAxis, zAxis;
    for (auto i = 0; i < 3; i ++)
        xAxis[i] = 0;
    zAxis = yAxis = xAxis;
    xAxis[0] = 1;
    yAxis[1] = 1;
    zAxis[2] = 1;
    ASSERT_EQUAL(dot(xAxis, yAxis), 0);
    ASSERT_EQUAL(dot(yAxis, zAxis), 0);
    ASSERT_EQUAL(dot(zAxis, xAxis), 0);
}

TEST(codegen_multiple_break) {
    auto instance = COMPILE(R"(
i32 test1():
    i32 sum: 0
    for i < 10:
        for j < 5:
            break continue if i == j
        sum ++
    return sum

i32 test2():
    i32 sum: 0
    for i < 10:
        for j < 10:
            for k < 10:
                break break if i != 5
                sum ++
    return sum
)");

    auto exec = load(instance.artifact);
    auto test1 = lookup<i32()>("test1()i32", exec);
    // TODO: Fix continue in general.
    // ASSERT_EQUAL(test1(), 5);

    auto test2 = lookup<i32()>("test2()i32", exec);
    ASSERT_EQUAL(test2(), 100);
}
