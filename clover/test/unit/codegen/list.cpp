#include "clover/test/unit/helpers.h"


TEST(codegen_append_list) {
    auto instance = COMPILE(R"(
type List:
    case Cons:
        i32 value
        List* next
    case Nil

use List.*

own List* append(List* a, own List* b):
    match a:
        case Cons(x, xs):
            new Cons(x, xs.append(b))
        case Nil:
            b

own List* cons(i32 x, List* xs):
    new Cons(x, xs)

i32 car(List* l):
    match l:
        case Cons(x, xs): x
        case Nil: 0

List* cdr(List* l):
    match l:
        case Cons(x, xs): xs
        case Nil: Nil

var nil: Nil
)");

    auto exec = load(instance.artifact);
    auto nil = lookup<i32>("nil", exec);
    auto cons = lookup<void*(i32, void*)>("cons(i32,List*)List*own", exec);
    auto car = lookup<i32(void*)>("car(List*)i32", exec);
    auto cdr = lookup<void*(void*)>("cdr(List*)List*", exec);
    auto append = lookup<void*(void*, void*)>("append(List*,List*own)List*own", exec);

    void* a = nil;
    for (i32 i = 20; i > 10; i --)
        a = cons(i, a);
    void* b = nil;
    for (i32 i = 10; i > 0; i --)
        b = cons(i, b);

    void* combined = append(b, a);
    for (i32 i = 1; i <= 20; i ++) {
        i32 x = car(combined);
        combined = cdr(combined);
        ASSERT_EQUAL(x, i);
    }

    ASSERT_EQUAL(combined, nil);
}