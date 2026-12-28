#include "clover/test/unit/helpers.h"


TEST(codegen_count_subtrees) {
    // Adapted from an impromptu OCaml benchmark written by blueberrywren
    auto instance = COMPILE(R"(
type Tree:
    case Leaf
    case Branch:
        i32 item
        own Tree* left, right
use Tree.*

i32 x: 10
i32 rand():
    x = (x * 27527 + 27791) % 41231
    return x

own Tree* makeTree(i32 max, i32 depth):
    if depth <= 1:
        return Leaf
    new Branch(rand() % max, makeTree(max, depth - 1), makeTree(max, depth - 1))

bool isSub(Tree* t, Tree* k):
    match (t, k):
        case (Leaf, x): true
        case (Branch(x, a, b), Branch(y, q, w)):
            if x == y and isSub(a, q) and isSub(b, w):
                return true
            isSub(t, q) or isSub(t, w)
        else:
            false

i32 countSubtrees(Tree* a, Tree* t):
    match a:
        case Leaf: 1
        case Branch(i, x, y):
            (1 if isSub(a, t) else 0) + countSubtrees(x, t) + countSubtrees(y, t)

i32 benchmark(i32 x):
    var t: makeTree(10, x), f: makeTree(9, x)
    return countSubtrees(f, t)
)");

    auto exec = load(instance.artifact);
    auto benchmark = lookup<i32(i32)>("benchmark(i32)i32", exec);
    ASSERT_EQUAL(benchmark(11), 1848);
}
