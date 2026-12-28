#include "clover/test/unit/helpers.h"

TEST(codegen_generic_type_basic) {
    auto instance = COMPILE(R"(
type Pair(type A, type B):
    A first
    B second

i32 foo():
    var pair: Pair(i32, i32)(14, 28)
    return pair.first + pair.second
)");

    auto exec = load(instance.artifact);
    auto foo = lookup<i32()>("foo()i32", exec);
    ASSERT_EQUAL(foo(), 42);
}

TEST(codegen_generic_linked_list_explicit) {
    auto instance = COMPILE(R"(
type List(type T):
    case Nil
    case Cons:
        T data
        own List(T)* next

own List(T)* cons(type T, T data, own List(T)* next):
    new List(T).Cons(data, next)

List(T)* cdr(type T, List(T)* list):
    match list:
        case List(T).Nil: List(T).Nil
        case List(T).Cons(x, xs): xs

T car(type T, List(T)* list):
    match list:
        case List(T).Nil: 0
        case List(T).Cons(x, xs): x

i32 test():
    var list: cons(1, cons(2, cons(3, List(i32).Nil)))
    var sum: 0
    while list is not List(i32).Nil:
        sum += car(list)
        list = cdr(list)
    return sum
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 6);
}

TEST(codegen_generic_linked_list_implicit) {
    auto instance = COMPILE(R"(
type List:
    case Cons:
        var data
        own List* next
    case Nil

use List.*

own List* cons(data, own List* next):
    new Cons(data, next)

fun cdr(List* list):
    match list:
        case Nil: Nil
        case Cons(x, xs): xs

fun car(List* list):
    match list:
        case Nil: 0
        case Cons(x, xs): x

i32 test():
    var list: cons(1, cons(2, cons(3, Nil)))
    var sum: 0
    while list is not Nil:
        sum += car(list)
        list = cdr(list)
    return sum
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);
    ASSERT_EQUAL(test(), 6);
}

TEST(codegen_generic_vector_explicit) {
    auto instance = COMPILE(R"(
type Vec(type T):
    own T[] buffer
    u64 size

Vec(T) makeVector(type T):
    Vec(T)(own T[](new T[4]), 0)

void grow(type T, Vec(T)* vec):
    var new_buffer: new T[|vec.buffer| * 2]
    var i: 0
    for i < vec.size:
        new_buffer[i] = vec.buffer[i]
    vec.buffer = own T[](new_buffer)

void push(type T, Vec(T)* vec, T i):
    if vec.size >= |vec.buffer|:
        vec.grow()
    vec.buffer[vec.size ++] = i

u64 length(type T, Vec(T)* vec):
    vec.size

T at(type T, Vec(T)* vec, u64 i):
    vec.buffer[i]

T[] slice(type T, Vec(T)* vec):
    vec.buffer[:vec.size]

i32 test():
    var vec: makeVector(i32)
    for i < 13:
        vec.push(i)

    var evens: makeVector(i32)
    for i < vec.length():
        evens.push(vec.at(i)) if vec.at(i) % 2 == 0

    var sum: 0
    for i < evens.length():
        sum += evens.at(i)
    return sum
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(test(), 42);
}

TEST(codegen_iterate_tuple) {
    auto instance = COMPILE(R"(
i32 test():
    var tuple: (1, 2, 3)
    var sum: 0
    for x in tuple:
        sum += x
    return sum
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(test(), 6);
}

TEST(codegen_generic_doubly_linked_list) {
    auto instance = COMPILE(R"(
type Node:
    case Nil
    case Cell:
        var item
        Node* prev
        own Node* next
use Node.*

type DoublyLinkedList(type T):
    own Node(T)* head
    Node(T)* tail

DoublyLinkedList empty():
    DoublyLinkedList(Nil(), Nil())

void prepend(DoublyLinkedList* list, x):
    if list.head is Nil:
        list.head = new Cell(x, Nil, Nil)
        list.tail = list.head
        return
    list.head = new Cell(x, Nil, list.head)

void insert(DoublyLinkedList* list, Node* position, x):
    var next: n if position is Cell(i, p, n) else Nil
    var newNode: new Cell(x, position, next)
    if next is Cell* cell:
        cell.prev = newNode
    if position is Cell* cell:
        cell.next = newNode
        if position == list.tail:
            list.tail = cell.next

void append(DoublyLinkedList* list, x):
    if list.head is Nil:
        list.head = new Cell(x, Nil, Nil)
        list.tail = list.head
        return
    insert(list, list.tail, x)

i32 test():
    var list: empty()
    list.append(3)
    list.append(4)
    list.append(5)
    list.prepend(1)
    list.prepend(2)

    Node* it: list.head
    var total: 0
    while it is Cell(item, p, n):
        total += item
        it = n
    return total
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(test(), 15);
}

TEST(codegen_iterate_range) {
    auto instance = COMPILE(R"(
type Range:
    var low, high

fun iter(Range range): range
fun next(Range range): Range(range.low + 1, range.high)
fun done(Range range): range.low == range.high
fun peek(Range range): range.low

fun range(xs):
    var min: xs.peek(), max: min
    for i in xs:
        min = i if i < min
        max = i if i > max
    Range(min, max + 1)

i32 test():
    var nums: [4, 2, 3, 1, 5]
    var r: range(nums)
    var r2: range(r)
    var sum: 0
    for i in r2:
        sum += i
    return sum
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(test(), 15);
}
