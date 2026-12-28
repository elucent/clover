#include "clover/test/unit/helpers.h"

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_integer_vector,
    auto instance = COMPILE_SUBST(R"(
type IntVector:
    own $T[] buffer
    $T size

own IntVector* makeVector():
    var buffer: new $T[4]
    $T i: 0
    while i < |buffer|:
        buffer[i ++] = 0
    new IntVector(own $T[](buffer), 0)

void grow(IntVector* vec):
    var new_buffer: new $T[|vec.buffer| * 2]
    $T i: 0
    while i < vec.size:
        new_buffer[i] = vec.buffer[i ++]
    vec.buffer = own $T[](new_buffer)

void push(IntVector* vec, $T i):
    if vec.size >= |vec.buffer|:
        vec.grow()
    vec.buffer[vec.size ++] = i

$T length(IntVector* vec):
    vec.size

$T at(IntVector* vec, $T i):
    vec.buffer[i]
)");

    auto exec = load(instance.artifact);
    auto makeVector = lookup<void*()>("makeVector", exec);
    auto grow = lookup<void(void*)>("grow", exec);
    auto push = lookup<void(void*, type)>("push", exec);
    auto at = lookup<type(void*, type)>("at", exec);
    auto length = lookup<type(void*)>("length", exec);

    auto v = makeVector();
    ASSERT_EQUAL(length(v), 0);

    push(v, 42);
    ASSERT_EQUAL(length(v), 1);
    ASSERT_EQUAL(at(v, 0), 42);

    push(v, 43);
    push(v, 44);
    push(v, 45);
    ASSERT_EQUAL(length(v), 4);
    ASSERT_EQUAL(at(v, 0), 42);
    ASSERT_EQUAL(at(v, 1), 43);
    ASSERT_EQUAL(at(v, 2), 44);
    ASSERT_EQUAL(at(v, 3), 45);

    push(v, 46);
    ASSERT_EQUAL(length(v), 5);
    ASSERT_EQUAL(at(v, 0), 42);
    ASSERT_EQUAL(at(v, 1), 43);
    ASSERT_EQUAL(at(v, 2), 44);
    ASSERT_EQUAL(at(v, 3), 45);
    ASSERT_EQUAL(at(v, 4), 46);
)

