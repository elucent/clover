#include "clover/test/unit/helpers.h"

TEST(codegen_match_int) {
    auto instance = COMPILE(R"(
i32 fibonacci(i32 n):
    match n:
        case 0:
            0
        case 1:
            1
        else:
            fibonacci(n - 1) + fibonacci(n - 2)
)");

    auto exec = load(instance.artifact);
    auto fibonacci = lookup<i32(i32)>("fibonacci(i32)i32", exec);
    ASSERT_EQUAL(fibonacci(0), 0);
    ASSERT_EQUAL(fibonacci(1), 1);
    ASSERT_EQUAL(fibonacci(10), 55);
}

TEST(codegen_match_union) {
    auto instance = COMPILE(R"(
type List:
    case Cons:
        i32 value
        List* next
    case Nil
var nil: List.Nil()
var three: List.Cons(3, &nil)
var two: List.Cons(2, &three)
var one: List.Cons(1, &two)

i32 sum(List list):
    match list:
        case List.Cons(x, xs):
            x + sum(*xs)
        case List.Nil:
            0
)");

    auto exec = load(instance.artifact);
    auto list = lookup<triple<u32, i32, void*>>("one", exec);
    auto sum = lookup<i64(triple<u32, i32, void*>)>("sum(List)i32", exec);

    ASSERT_EQUAL(sum(*list), 6);
}

TEST(codegen_match_slice) {
    auto instance = COMPILE(R"(
i32 matchPrefix(i32[] numbers) match numbers:
    case [1, 2, 3, x, y]:
        x + y
    else:
        42

i32 sum(i32[] numbers):
    var result: 0
    result += numbers[i] for i < |numbers|
    return result

i32 matchSplat(i32[] numbers) match numbers:
    case [1, 2, 3, xs...]:
        sum(xs)
    else:
        42
)");

    auto exec = load(instance.artifact);
    auto matchPrefix = lookup<i32(slice<i32>)>("matchPrefix(i32[])i32", exec);
    auto matchSplat = lookup<i32(slice<i32>)>("matchSplat(i32[])i32", exec);
    auto matchInternal = lookup<i32(slice<i32>)>("matchInternal(i32[])i32", exec);

    array<i32, 5> arrayMatch;
    for (i32 i = 1; i <= 5; i ++)
        arrayMatch[i - 1] = i;
    array<i32, 5> arrayDoesntMatch = arrayMatch;
    arrayDoesntMatch[2] = 42;

    ASSERT_EQUAL(matchPrefix(arrayMatch), 9);
    ASSERT_EQUAL(matchPrefix(arrayDoesntMatch), 42);

    array<i32, 10> arrayToSum;
    for (i32 i = 1; i <= 10; i ++)
        arrayToSum[i - 1] = i;

    ASSERT_EQUAL(matchSplat(arrayMatch), 9);
    ASSERT_EQUAL(matchSplat(arrayDoesntMatch), 42);
    ASSERT_EQUAL(matchSplat(arrayToSum), 49);
}

TEST(codegen_match_tuple) {
    auto instance = COMPILE(R"(
type Vec3:
    i32 x, y, z

type Axis:
    case X
    case Y
    case Z

i32 abs(i32 x):
    x if x >= 0 else -x

Axis primaryAxis(Vec3 v) match v.xyz:
    case (1, 0, 0):
        Axis.X
    case (0, 1, 0):
        Axis.Y
    case (0, 0, 1):
        Axis.Z
    case (x, y, z):
        return Axis.X if abs(x) >= abs(y) and abs(x) >= abs(z)
        return Axis.Y if abs(y) >= abs(z)
        return Axis.Z

var xAxis: Axis.X
var yAxis: Axis.Y
var zAxis: Axis.Z
)");

    auto exec = load(instance.artifact);
    auto primaryAxis = lookup<i32(array<i32, 3>)>("primaryAxis(Vec3)Axis", exec);
    auto xAxis = *lookup<i32>("xAxis", exec);
    auto yAxis = *lookup<i32>("yAxis", exec);
    auto zAxis = *lookup<i32>("zAxis", exec);

    array<i32, 3> xVec;
    xVec[0] = 1;
    xVec[1] = xVec[2] = 0;
    ASSERT_EQUAL(primaryAxis(xVec), xAxis);

    array<i32, 3> yVec;
    yVec[0] = yVec[2] = 0;
    yVec[1] = 1;
    ASSERT_EQUAL(primaryAxis(yVec), yAxis);

    array<i32, 3> zVec;
    zVec[0] = zVec[1] = 0;
    zVec[2] = 1;
    ASSERT_EQUAL(primaryAxis(zVec), zAxis);

    array<i32, 3> mystery;
    mystery[0] = 3;
    mystery[1] = -4;
    mystery[2] = 2;
    ASSERT_EQUAL(primaryAxis(mystery), yAxis);
}

TEST(codegen_is_simple) {
    auto instance = COMPILE(R"(
type Cases:
    case A
    case B
    case C: i32
use Cases.*

i32 mystery(Cases* obj):
    if obj is A:
        1
    else if obj is B:
        2
    else if obj is C(x):
        x + 21
    else: 42

own Cases* makeA(): A
own Cases* makeB(): B
own Cases* makeC(i32 x): new C(x)
)");

    auto exec = load(instance.artifact);
    auto mystery = lookup<i32(void*)>("mystery(Cases*)i32", exec);
    auto makeA = lookup<void*()>("makeA()Cases*own", exec);
    auto makeB = lookup<void*()>("makeB()Cases*own", exec);
    auto makeC = lookup<void*(i32)>("makeC(i32)Cases*own", exec);

    auto a = makeA();
    auto b = makeB();
    auto c = makeC(21);

    ASSERT_EQUAL(mystery(a), 1);
    ASSERT_EQUAL(mystery(b), 2);
    ASSERT_EQUAL(mystery(c), 42);
}

TEST(codegen_var_destructuring) {
    auto instance = COMPILE(R"(
type Named: i32
type Pair: i32 x, y

i32 mystery():
    var a: Named(7)
    var b: Pair(7, 7)
    var c: [7, 7, 7]
    var Named(x): a
    var Pair(y, z): b
    var [w, etc...]: c
    return x + y + z + w + etc[0] + etc[1]
)");

    auto exec = load(instance.artifact);
    auto mystery = lookup<i32()>("mystery()i32", exec);
    ASSERT_EQUAL(mystery(), 42);
}
