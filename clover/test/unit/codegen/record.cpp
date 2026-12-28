#include "clover/test/unit/helpers.h"

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_get_local_field,
    auto instance = COMPILE_SUBST(R"(
type Foo:
    $T x, y, z
type Bar:
    $T a, b
    Foo foo

$T get_field(i32 i):
    var foo: Foo(1, 2, 3)
    return foo.x if i == 0
    return foo.y if i == 1
    return foo.z if i == 2
    return -1

$T get_nested_field(i32 i):
    var bar: Bar(1, 2, Foo(3, 4, 5))
    return bar.a if i == 0
    return bar.b if i == 1
    return bar.foo.x if i == 2
    return bar.foo.y if i == 3
    return bar.foo.z if i == 4
    return -1
)");

    auto exec = load(instance.artifact);
    auto get_field = lookup<type(i32)>("get_field", exec);
    auto get_nested_field = lookup<type(i32)>("get_nested_field", exec);

    ASSERT_EQUAL(get_field(0), 1);
    ASSERT_EQUAL(get_field(1), 2);
    ASSERT_EQUAL(get_field(2), 3);
    ASSERT_EQUAL(get_field(3), -1);

    ASSERT_EQUAL(get_nested_field(0), 1);
    ASSERT_EQUAL(get_nested_field(1), 2);
    ASSERT_EQUAL(get_nested_field(2), 3);
    ASSERT_EQUAL(get_nested_field(3), 4);
    ASSERT_EQUAL(get_nested_field(4), 5);
    ASSERT_EQUAL(get_nested_field(5), -1);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_static_linked_list,
    auto instance = COMPILE_SUBST(R"(
type List:
    $T item
    List* next

var last: List(3, &last)
var middle: List(2, &last)
var first: List(1, &middle)

List* get_list(): &first

$T sum_list(List* list):
    if list.next == list:
        return list.item
    return list.item + sum_list(list.next)

$T get_sum():
    return first.sum_list()
)");

    auto exec = load(instance.artifact);
    auto get_list = lookup<void*()>("get_list", exec);
    auto sum_list = lookup<type(void*)>("sum_list", exec);
    auto get_sum = lookup<type()>("get_sum", exec);

    void* list = get_list();
    ASSERT_EQUAL(sum_list(list), 6);

    ASSERT_EQUAL(get_sum(), 6);
);

TEST(codegen_compare_atom_only) {
    auto instance = COMPILE(R"(
type Color:
    case Red
    case Yellow
    case Green
    case Blue
    case Purple
use Color.*

i32 countMatching(Color[] colors, Color color):
    var count: 0
    for c in colors:
        if c == color:
            count ++
    return count

i32 countNotMatching(Color[] colors, Color color):
    var count: 0
    for c in colors:
        if c != color:
            count ++
    return count

var colors: [Red, Red, Green, Yellow, Blue, Yellow, Green, Green, Red, Yellow]

i32 test1(): countMatching(colors, Red)
i32 test2(): countMatching(colors, Blue)
i32 test3(): countNotMatching(colors, Purple)
i32 test4(): countNotMatching(colors, Green)
)");

    auto exec = load(instance.artifact);
    auto test1 = lookup<i32()>("test1()i32", exec);
    auto test2 = lookup<i32()>("test2()i32", exec);
    auto test3 = lookup<i32()>("test3()i32", exec);
    auto test4 = lookup<i32()>("test4()i32", exec);

    ASSERT_EQUAL(test1(), 3);
    ASSERT_EQUAL(test2(), 1);
    ASSERT_EQUAL(test3(), 10);
    ASSERT_EQUAL(test4(), 7);
}

TEST(codegen_iterate_tuple_zipped) {
    auto instance = COMPILE(R"(
bool test1():
    var tuple: (0, 1, 2, 3), result: true
    for x in tuple, y < |tuple|:
        result = x == y and result
    return result

i32 test2():
    var tuple: (1, 2, 3), arr: [4, 5, 6], sum: 0
    for x in tuple, y in arr:
        sum += x + y
    return sum
)");

    auto exec = load(instance.artifact);

    auto test1 = lookup<bool()>("test1()bool", exec);
    ASSERT(test1());

    auto test2 = lookup<i32()>("test2()i32", exec);
    ASSERT_EQUAL(test2(), 21);
}

TEST(codegen_iterate_tuple_conditional) {
    auto instance = COMPILE(R"(
i32 test():
    var tuple: (0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12), sum: 0
    for x in tuple until x > 8, i < 100 if i % 2 == 0:
        sum += x
    return sum # 2 + 4 + 6 + 8
)");

    auto exec = load(instance.artifact);

    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 20);
}

TEST(codegen_splat_constructor) {
    auto instance = COMPILE(R"(
type Foo:
    i32 x, y, z, w

i32 Foo.mystery():
    x + y + z + w

i32 test1():
    var tup: (1, 2, 3, 4)
    var foo: Foo(tup...)
    var smaller: (2, 3, 4)
    var bar: Foo(1, smaller...)
    var evensmaller: (2, 3)
    var baz: Foo(1, evensmaller..., 4)
    var half: (1, 2), otherhalf: (3, 4)
    var quux: Foo(half..., otherhalf...)
    return foo.mystery() + bar.mystery() + baz.mystery() + quux.mystery()

i32 test2():
    var tup: (42,)
    var num: tup... as i32
    return num

i32 test3():
    var tup: ('a',)
    var num: tup... as i32
    return num

type Cases:
    type A
    type B: i32
use Cases.*

i32 test4():
    var a: A(()...)
    var B(x): B((42,)...)
    return x
)");

    auto exec = load(instance.artifact);

    auto test1 = lookup<i32()>("test1()i32", exec);
    ASSERT_EQUAL(test1(), 40);

    auto test2 = lookup<i32()>("test2()i32", exec);
    ASSERT_EQUAL(test2(), 42);

    auto test3 = lookup<i32()>("test3()i32", exec);
    ASSERT_EQUAL(test3(), 97);

    auto test4 = lookup<i32()>("test4()i32", exec);
    ASSERT_EQUAL(test4(), 42);
}

TEST(codegen_overload_brackets) {
    auto instance = COMPILE(R"(
type Box: i32 x, y

i32 Box*.get(i32 i):
    x if i == 0 else y

i32 test():
    var box: Box(20, 22)
    return box[0] + box[1]
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(test(), 42);
}

