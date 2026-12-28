#include "clover/test/unit/helpers.h"

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_get_index,
    auto instance = COMPILE_SUBST(R"(
$T sum_slice($T[] xs):
    $T sum: 0
    u32 i: 0
    while i < |xs|:
        sum = sum + xs[i]
        i = i + 1
    return sum

$T sum_array($T[8] xs, u32 i, u32 n):
    $T sum: 0
    while i < n and i < |xs|:
        sum = sum + xs[i]
        i = i + 1
    return sum
)");
    auto exec = load(instance.artifact);
    auto sum_slice = lookup<type(const_slice<type>)>("sum_slice", exec);
    auto sum_array = lookup<type(array<type, 8>, u32, u32)>("sum_array", exec);

    array<type, 8> nums;
    for (u32 i = 0; i < 8; i ++)
        nums[i] = i;
    ASSERT_EQUAL(sum_slice(nums[{0, 0}]), 0);
    ASSERT_EQUAL(sum_slice(nums[{1, 5}]), 10);
    ASSERT_EQUAL(sum_slice(nums), 28);

    ASSERT_EQUAL(sum_array(nums, 0, 0), 0);
    ASSERT_EQUAL(sum_array(nums, 1, 5), 10);
    ASSERT_EQUAL(sum_array(nums, 0, 8), 28);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_swap,
    auto instance = COMPILE_SUBST(R"(
void swap($T* x, $T* y):
    var t: *x
    *x = *y
    *y = t

void xorswap($T* x, $T* y):
    *x = *x ^ *y
    *y = *x ^ *y
    *x = *x ^ *y
)");
    auto exec = load(instance.artifact);
    auto swap = lookup<void(type*, type*)>("swap", exec);
    auto xorswap = lookup<void(type*, type*)>("xorswap", exec);
    type x = 42, y = 43;
    swap(&x, &y);
    ASSERT_EQUAL(x, 43);
    ASSERT_EQUAL(y, 42);

    xorswap(&x, &y);
    ASSERT_EQUAL(x, 42);
    ASSERT_EQUAL(y, 43);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_set_index,
    auto instance = COMPILE_SUBST(R"(
void copy_slice($T[] dst, i32 i, $T[] src, i32 j, i32 n):
    var k: 0
    while k < n:
        dst[i + k] = src[j + k]
        k = k + 1

void transpose($T[4][4]* mat):
    var i: 0
    while i < 4:
        var j: 0
        while j < i:
            var tmp: mat[i][j]
            mat[i][j] = mat[j][i]
            mat[j][i] = tmp
            j = j + 1
        i = i + 1
)");
    auto exec = load(instance.artifact);
    auto copy_slice = lookup<void(slice<type>, i32, slice<type>, i32, i32)>("copy_slice", exec);
    auto transpose = lookup<void(array<array<type, 4>, 4>*)>("transpose", exec);

    type srcNums[4] = { 1, 2, 3, 4 };
    type dstNums[4];
    copy_slice({ dstNums, 4 }, 0, { srcNums, 4 }, 2, 2);
    copy_slice({ dstNums, 4 }, 2, { srcNums, 4 }, 0, 2);
    ASSERT_EQUAL(dstNums[0], 3);
    ASSERT_EQUAL(dstNums[1], 4);
    ASSERT_EQUAL(dstNums[2], 1);
    ASSERT_EQUAL(dstNums[3], 2);

    array<array<type, 4>, 4> matrix;
    for (u32 i = 0; i < 4; i ++) for (u32 j = 0; j < 4; j ++)
        matrix[i][j] = 0;
    for (u32 i = 0; i < 4; i ++)
        matrix[i][i] = 1;

    transpose(&matrix);
    ASSERT_EQUAL(matrix[0][0], 1);
    ASSERT_EQUAL(matrix[1][1], 1);
    ASSERT_EQUAL(matrix[2][2], 1);
    ASSERT_EQUAL(matrix[3][3], 1);

    matrix[3][0] = 42;
    matrix[0][3] = 43;
    transpose(&matrix);
    ASSERT_EQUAL(matrix[0][3], 42);
    ASSERT_EQUAL(matrix[3][0], 43);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_get_slice,
    auto instance = COMPILE_SUBST(R"(
$T[] as_slice($T[8]* xs):
    return xs[:]

$T[] take_arr($T[8]* xs, u32 n):
    return xs[:n]

$T[] drop_arr($T[8]* xs, u32 n):
    return xs[n:]

$T[] slice_arr($T[8]* xs, u32 i, u32 j):
    return xs[i:j]

$T[] identity($T[] xs):
    return xs[:]

$T[] take($T[] xs, u32 n):
    return xs[:n]

$T[] drop($T[] xs, u32 n):
    return xs[n:]

$T[] slice($T[] xs, u32 i, u32 j):
    return xs[i:j]
)");
    auto exec = load(instance.artifact);
    auto as_slice = lookup<slice<type>(array<type, 8>*)>("as_slice", exec);
    auto take_arr = lookup<slice<type>(array<type, 8>*, u32)>("take_arr", exec);
    auto drop_arr = lookup<slice<type>(array<type, 8>*, u32)>("drop_arr", exec);
    auto slice_arr = lookup<slice<type>(array<type, 8>*, u32, u32)>("slice_arr", exec);

    auto identity = lookup<slice<type>(slice<type>)>("identity", exec);
    auto take = lookup<slice<type>(slice<type>, u32)>("take", exec);
    auto drop = lookup<slice<type>(slice<type>, u32)>("drop", exec);
    auto slice_fn = lookup<slice<type>(slice<type>, u32, u32)>("slice", exec);

    array<type, 8> nums;
    for (u32 i = 0; i < 8; i ++)
        nums[i] = i;
    slice<type> slice = nums[{0, 8}];

    ASSERT_EQUAL(as_slice(&nums).size(), 8);
    ASSERT_EQUAL(as_slice(&nums)[4], 4);

    ASSERT_EQUAL(take_arr(&nums, 3).size(), 3);
    ASSERT_EQUAL(take_arr(&nums, 3)[2], 2);

    ASSERT_EQUAL(drop_arr(&nums, 5).size(), 3);
    ASSERT_EQUAL(drop_arr(&nums, 5)[0], 5);

    ASSERT_EQUAL(slice_arr(&nums, 2, 7).size(), 5);
    ASSERT_EQUAL(slice_arr(&nums, 2, 7)[0], 2);
    ASSERT_EQUAL(slice_arr(&nums, 2, 7)[4], 6);

    ASSERT_EQUAL(identity(slice).size(), 8);
    ASSERT_EQUAL(identity(slice)[4], 4);

    ASSERT_EQUAL(take(slice, 3).size(), 3);
    ASSERT_EQUAL(take(slice, 3)[2], 2);

    ASSERT_EQUAL(drop(slice, 5).size(), 3);
    ASSERT_EQUAL(drop(slice, 5)[0], 5);

    ASSERT_EQUAL(slice_fn(slice, 2, 7).size(), 5);
    ASSERT_EQUAL(slice_fn(slice, 2, 7)[0], 2);
    ASSERT_EQUAL(slice_fn(slice, 2, 7)[4], 6);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_apply_func_to_array,
    auto instance = COMPILE_SUBST(R"(
void map($T($T) f, $T[] input, $T[] out):
    var i: 0
    while i < |input| and i < |out|:
        out[i] = f(input[i])
        i = i + 1

void map_in_place($T($T) f, $T[] inout):
    var i: 0
    while i < |inout|:
        inout[i] = f(inout[i])
        i = i + 1

$T fold($T($T, $T) f, $T[] input, $T x):
    var i: 0
    while i < |input|:
        x = f(x, input[i])
        i = i + 1
    return x

$T add($T x, $T y):
    x + y

$T sum($T[] input):
    return fold(add, input, 0)
)");

    auto exec = load(instance.artifact);
    auto map = lookup<void(pair<type(*)(type), void*>, const_slice<type>, slice<type>)>("map", exec);
    auto map_in_place = lookup<void(pair<type(*)(type), void*>, slice<type>)>("map_in_place", exec);
    auto fold = lookup<type(pair<type(*)(type, type), void*>, const_slice<type>, type)>("fold", exec);
    auto sum = lookup<type(const_slice<type>)>("sum", exec);

    auto inc = [](type x) -> type { return x + 1; };
    auto mul = [](type x, type y) -> type { return x * y; };

    array<type, 8> input;
    for (u32 i = 0; i < 8; i ++)
        input[i] = i;

    array<type, 8> output;
    map({ inc, nullptr }, input, output);
    for (u32 i = 0; i < 8; i ++)
        ASSERT_EQUAL(output[i], i + 1);
    map_in_place({ inc, nullptr }, output[{0, 4}]);
    for (u32 i = 0; i < 4; i ++)
        ASSERT_EQUAL(output[i], i + 2);
    for (u32 i = 4; i < 8; i ++)
        ASSERT_EQUAL(output[i], i + 1);

    ASSERT_EQUAL(fold({ mul, nullptr }, input[{1, 2}], 1), 1);
    ASSERT_EQUAL(fold({ mul, nullptr }, input[{1, 5}], 1), 24);
    ASSERT_EQUAL(fold({ mul, nullptr }, input[{6, 8}], 1), 42);

    ASSERT_EQUAL(sum(input[{0, 5}]), 10);
    ASSERT_EQUAL(sum(input[{3, 8}]), 25);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_quick_sort,
    auto instance = COMPILE_SUBST(R"(
void swap($T* a, $T* b):
  $T t: *a
  *a = *b
  *b = t

void cmpswap($T* a, $T* b):
    swap(a, b) if *b < *a

void insort($T[] xs):
    var i: 1
    while i < |xs|:
        var j: i ++
        swap(&xs[j - 1], &xs[j --]) until j == 0 or xs[j - 1] < xs[j]

void qsort($T[] xs):
    var n: |xs|
    return if n <= 1
    if n <= 2:
        cmpswap(&xs[0], &xs[1])
    else if n <= 3:
        cmpswap(&xs[0], &xs[2])
        cmpswap(&xs[0], &xs[1])
        cmpswap(&xs[1], &xs[2])
    else if n <= 4:
        cmpswap(&xs[0], &xs[2])
        cmpswap(&xs[1], &xs[3])
        cmpswap(&xs[0], &xs[1])
        cmpswap(&xs[2], &xs[3])
        cmpswap(&xs[1], &xs[2])
    else if n <= 5:
        cmpswap(&xs[0], &xs[3])
        cmpswap(&xs[1], &xs[4])
        cmpswap(&xs[0], &xs[2])
        cmpswap(&xs[1], &xs[3])
        cmpswap(&xs[0], &xs[1])
        cmpswap(&xs[2], &xs[4])
        cmpswap(&xs[1], &xs[2])
        cmpswap(&xs[3], &xs[4])
        cmpswap(&xs[2], &xs[3])
    else if n <= 32:
        insort(xs)
    else:
        var mid: n / 2
        swap(&xs[0], &xs[mid]) if xs[mid] < xs[0]
        swap(&xs[0], &xs[n - 1]) if xs[n - 1] < xs[0]
        swap(&xs[mid], &xs[n - 1]) if xs[n - 1] < xs[mid]
        var item: xs[mid], pivot: 0
        while true:
            var a: 0, b: n - 1
            a ++ while xs[a] < item
            b -- while item < xs[b]
            if a >= b:
                pivot = b then break
            swap(&xs[a], &xs[b])
        qsort(xs[0:pivot + 1])
        qsort(xs[pivot + 1:n])
)");

    auto exec = load(instance.artifact);
    auto insort = lookup<void(slice<type>)>("insort", exec);
    auto qsort = lookup<void(slice<type>)>("qsort", exec);

    {
        array<type, 100> numbers;
        for (type i = 0; i < 100; i ++)
            numbers[i] = 100 - i;

        insort(numbers);

        for (type i = 0; i < 100; i ++)
            ASSERT_EQUAL(numbers[i], i + 1);
    }
    {
        array<type, 100> numbers;
        for (type i = 0; i < 100; i ++)
            numbers[i] = 100 - i;

        qsort(numbers);

        for (type i = 0; i < 100; i ++)
            ASSERT_EQUAL(numbers[i], i + 1);
    }
)

TEST(codegen_string_literal) {
    auto instance = COMPILE(R"(
i8[] global: "foo"
i8[3] local():
    "bar"

i32 strlen(i8[] s):
    |s|

i8 maxbyte(i8[] s):
    var max: 0
    for i < |s|:
        max = s[i] if s[i] > max
    return max

i32 test():
    strlen(local()) + strlen(global)
)");

    auto exec = load(instance.artifact);
    auto global = lookup<const_slice<i8>>("global", exec);
    auto local = lookup<array<i8, 3>()>("local()i8[3]", exec);
    auto maxbyte = lookup<i8(const_slice<i8>)>("maxbyte(i8[])i8", exec);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(maxbyte(*global), 'o');
    ASSERT_EQUAL(maxbyte(local()), 'r');
    ASSERT_EQUAL(test(), 6);
}

TEST(codegen_strcat_arrays) {
    auto instance = COMPILE(R"(
own i8[] strcat(i8[] a, i8[] b):
    var result: new i8[|a| + |b|]
    result[i] = a[i] for i < |a|
    result[|a| + i] = b[i] for i < |b|
    return own i8[](result)

own i8[] strcatSetSlice(i8[] a, i8[] b):
    var result: new i8[|a| + |b|]
    result[:|a|] = a
    result[|a|:] = b
    return own i8[](result)

own i8[] doStrcat():
    return strcat("cd", "efg")
)");

    auto exec = load(instance.artifact);
    auto strcat = lookup<const_slice<i8>(const_slice<i8>, const_slice<i8>)>("strcat(i8[],i8[])i8[]own", exec);
    auto strcatSetSlice = lookup<const_slice<i8>(const_slice<i8>, const_slice<i8>)>("strcatSetSlice(i8[],i8[])i8[]own", exec);
    auto doStrcat = lookup<const_slice<i8>()>("doStrcat()i8[]own", exec);

    ASSERT_EQUAL(strcat(cstring("a"), cstring("b")), cstring("ab"));
    ASSERT_EQUAL(strcatSetSlice(cstring("abc"), cstring("def")), cstring("abcdef"));
    ASSERT_EQUAL(doStrcat(), cstring("cdefg"));
}

TEST(codegen_reverse_string) {
    auto instance = COMPILE(R"(
own i8[] reverse(i8[] xs):
    var result: new i8[|xs|]
    result[i] = xs[|xs| - i - 1] for i < |xs|
    return own i8[](result)
)");

    auto exec = load(instance.artifact);
    auto reverse = lookup<const_slice<i8>(const_slice<i8>)>("reverse(i8[])i8[]own", exec);

    ASSERT_EQUAL(reverse(cstring("")), cstring(""));
    ASSERT_EQUAL(reverse(cstring("abc")), cstring("cba"));
    ASSERT_EQUAL(reverse(cstring("the quick brown fox")), cstring("xof nworb kciuq eht"));
}

TEST(codegen_string_indexof) {
    auto instance = COMPILE(R"(
i32 indexof(i8[] haystack, i8[] needle):
    return 0 if |needle| == 0
    for i <= |haystack| - |needle|:
        bool mismatched: false
        for j < |needle|:
            if haystack[i + j] != needle[j]:
                mismatched = true
                break
        if not mismatched:
            return i
    return -1
)");

    auto exec = load(instance.artifact);
    auto indexof = lookup<i32(const_slice<i8>, const_slice<i8>)>("indexof(i8[],i8[])i32", exec);

    ASSERT_EQUAL(indexof(cstring("abcdef"), cstring("abc")), 0);
    ASSERT_EQUAL(indexof(cstring("abcdef"), cstring("def")), 3);
    ASSERT_EQUAL(indexof(cstring("the quick brown fox"), cstring("brown")), 10);
    ASSERT_EQUAL(indexof(cstring("foo bar foo bar"), cstring("bar")), 4);
    ASSERT_EQUAL(indexof(cstring("the quick brown fox"), cstring("lazy dog")), -1);
    ASSERT_EQUAL(indexof(cstring(""), cstring("abc")), -1);
    ASSERT_EQUAL(indexof(cstring("abc"), cstring("")), 0);
    ASSERT_EQUAL(indexof(cstring(""), cstring("")), 0);
}

TEST(codegen_string_is_palindrome) {
    auto instance = COMPILE(R"(
bool palindrome?(i8[] str):
    for i < |str|/2:
        return false if str[i] != str[|str| - i - 1]
    return true
)");

    auto exec = load(instance.artifact);
    auto palindrome = lookup<bool(const_slice<i8>)>("palindrome?(i8[])bool", exec);

    ASSERT(!palindrome(cstring("abcdef")));
    ASSERT(palindrome(cstring("racecar")));
    ASSERT(palindrome(cstring("")));
    ASSERT(palindrome(cstring("rats live on no evil star")));
}

TEST(codegen_histogram) {
    auto instance = COMPILE(R"(
i32 min(i32[] nums):
    i32 m: nums[0]
    for 1 <= i < |nums|:
        m = nums[i] if nums[i] < m
    return m

i32 max(i32[] nums):
    i32 m: nums[0]
    for 1 <= i < |nums|:
        m = nums[i] if nums[i] > m
    return m

void histogram(i32[] nums, i32[] buckets):
    var l: min(nums), h: max(nums), interval: (h - l + 1) / |buckets|
    buckets[(nums[i] - l) / interval] ++ for i < |nums|
)");

    auto exec = load(instance.artifact);
    auto histogram = lookup<void(const_slice<i32>, slice<i32>)>("histogram(i32[],i32[])void", exec);

    array<i32, 90> numbers;
    for (i32 i = 0; i < 80; i ++)
        numbers[i] = i;
    for (i32 i = 0; i < 10; i ++)
        numbers[80 + i] = i;

    array<i32, 8> h;
    for (u32 i = 0; i < 8; i ++)
        h[i] = 0;
    histogram(numbers, h);

    ASSERT_EQUAL(h[0], 20);
    for (i32 i = 1; i < 8; i ++)
        ASSERT_EQUAL(h[i], 10);
}

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_set_slice,
    auto instance = COMPILE_SUBST(R"(
$T[] getSlice($T[] a, u32 i, u32 j):
    a[i:j]
void setSlice($T[] a, u32 i, u32 j, $T[] b):
    a[i:j] = b
)");

    auto exec = load(instance.artifact);
    auto getSlice = lookup<slice<type>(slice<type>, u32, u32)>("getSlice", exec);
    auto setSlice = lookup<slice<type>(slice<type>, u32, u32, slice<type>)>("setSlice", exec);

    array<type, 10> arr;
    for (u32 i = 0; i < 10; i ++) arr[i] = i + 1;

    setSlice(arr, 1, 1, getSlice(arr, 5, 5)); // Zero-length, should be a no-op.
    for (u32 i = 0; i < 10; i ++)
        ASSERT_EQUAL(arr[i], i + 1);

    setSlice(arr, 9, 10, getSlice(arr, 8, 9)); // Set a single element, forward direction.
    setSlice(arr, 0, 1, getSlice(arr, 1, 2)); // Same in the backward direction.

    // Expect [2, 2, 3, 4, 5, 6, 7, 8, 9, 9]
    ASSERT_EQUAL(arr[0], 2);
    ASSERT_EQUAL(arr[9], 9);
    for (u32 i = 1; i < 9; i ++)
        ASSERT_EQUAL(arr[i], i + 1);

    setSlice(arr, 7, 10, getSlice(arr, 6, 9)); // Set multiple elements, overlapping, forward direction.
    setSlice(arr, 0, 3, getSlice(arr, 1, 4)); // Set multiple elements, overlapping, backward direction.

    // Expect [2, 3, 4, 4, 5, 6, 7, 7, 8, 9]
    array<type, 10> expected;
    expected[0] = 2;
    expected[1] = 3;
    expected[2] = 4;
    for (u32 i = 3; i < 7; i ++)
        expected[i] = i + 1;
    expected[7] = 7;
    expected[8] = 8;
    expected[9] = 9;
    for (u32 i = 0; i < 10; i ++)
        ASSERT_EQUAL(arr[i], expected[i]);

    setSlice(arr, 0, 10, getSlice(arr, 0, 10)); // Overwrite whole array, should be no-op.
    for (u32 i = 0; i < 10; i ++)
        ASSERT_EQUAL(arr[i], expected[i]);
)

FOR_EACH_INT(DEFINE_CODEGEN_TEST, codegen_splat_list,
    return;
    auto instance = COMPILE(R"(
own $T[] append($T[] a, $T[] b):
    return new [a..., b...]

$T foldAppendLocal($T[] a, $T[] b, $T($T, $T) f, $T x):
    var arr: [a..., b...], acc: x
    acc = f(acc, arr[i]) for i < |arr|
    return acc

$T add($T x, $T y): x + y
$T mul($T x, $T y): x * y
)");

    auto exec = load(instance.artifact);
    auto append = lookup<const_slice<type>(const_slice<type>, const_slice<type>)>("append", exec);
    auto foldAppendLocal = lookup<type(const_slice<type>, const_slice<type>, type(*)(type, type), type)>("foldAppendLocal", exec);
    auto add = lookup<type(type, type)>("add", exec);
    auto mul = lookup<type(type, type)>("mul", exec);

    array<type, 1> a, b, c, d;
    a[0] = 1;
    b[0] = 2;
    c[0] = 3;
    d[0] = 4;

    auto ab = append(a, b);
    ASSERT_EQUAL(ab.size(), 2);
    ASSERT_EQUAL(ab[0], 1);
    ASSERT_EQUAL(ab[1], 2);

    auto cd = append(c, d);
    ASSERT_EQUAL(cd.size(), 2);
    ASSERT_EQUAL(cd[0], 3);
    ASSERT_EQUAL(cd[1], 4);

    ASSERT_EQUAL(foldAppendLocal(ab, cd, add, 0), 10);
    ASSERT_EQUAL(foldAppendLocal(ab, cd, mul, 1), 24);
)

TEST(codegen_iterate_slice) {
    auto instance = COMPILE(R"(
i32 test():
    var nums: [1, 2, 3, 4], sum: 0
    for i in nums:
        sum += i
    return sum
)");

    auto exec = load(instance.artifact);
    auto test = lookup<i32()>("test()i32", exec);

    ASSERT_EQUAL(test(), 10);
}

TEST(codegen_in_expression) {
    auto instance = COMPILE(R"(
bool test(i32[] xs, i32 i):
    i in xs

bool testNot(i32[] xs, i32 i):
    i not in xs
)");

    auto exec = load(instance.artifact);
    auto test = lookup<bool(const_slice<i32>, i32)>("test(i32[],i32)bool", exec);
    auto testNot = lookup<bool(const_slice<i32>, i32)>("testNot(i32[],i32)bool", exec);

    array<i32, 5> nums;
    for (auto i = 0; i < 5; i ++)
        nums[i] = i;

    ASSERT(test(nums, 1));
    ASSERT(test(nums, 3));
    ASSERT(!test(nums, 5));
    ASSERT(!testNot(nums, 1));
    ASSERT(!testNot(nums, 3));
    ASSERT(testNot(nums, 5));
}

