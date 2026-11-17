#include "util/test/harness.h"
#include "util/ptrhax.h"
#include "util/rc.h"

struct Tree {
    i32 value;
    packed<rc<Tree>> left, right;

    inline Tree(i32 value_in):
        value(value_in) {}

    inline Tree(i32 value_in, packed<rc<Tree>>&& left_in, const packed<rc<Tree>>& right_in):
        value(value_in), left(move(left_in)), right(right_in) {}
};

inline packed<rc<Tree>> tree_with_depth(i32 n, i32& count) {
    if (n == 0)
        return ref<Tree>(count ++);
    auto left = tree_with_depth(n - 1, count);
    auto val = count ++;
    auto right = tree_with_depth(n - 1, count);
    return ref<Tree>(val, move(left), right);
}

template<typename IO, typename Format = Formatter<IO>>
inline IO format_impl(IO io, const packed<rc<Tree>>& tree) {
    if (!tree->left || !tree->right)
        return format(io, tree->value);
    return format(io, '(', tree->value, ' ', tree->left, ' ', tree->right, ')');
}

template<typename Func>
inline void tree_for_each(rc<Tree> tree, Func&& func) {
    if (tree->left)
        tree_for_each(tree->left, func);
    func(tree->value);
    if (tree->right)
        tree_for_each(tree->right, func);
}

struct List {
    ptr_tuple<own<List>, i16> pair;

    inline List(own<List>&& next_in, i16 value_in):
        pair(move(next_in), value_in) {}

    inline i16 car() {
        return pair.tag();
    }

    inline List* cdr() {
        return pair.pointer().get();
    }
};

TEST(packed_binarytrees) {
    auto m = none<i32>();
    ASSERT_EQUAL(!!m, false);

    i32 id = 0;
    auto tree = tree_with_depth(3, id);

    vec<i32> nums;
    packed<own<List>> list;
    tree_for_each(tree, [&](i32 i) { list = box<List>(move(list), i); });
    List* iter = list.get();
    i32 value = 14;
    while (iter) {
        ASSERT_EQUAL(value, iter->car());
        iter = iter->cdr();
        value --;
    }
}