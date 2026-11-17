#include "util/test/harness.h"

TEST(string_split) {
    auto str = cstring("abc def ghi jkl ");
    for (auto word : str.split(' '))
        println(word);
}