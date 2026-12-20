#include "util/test/harness.h"
#include "util/sym.h"

TEST(sym_consistent) {
    SymbolTable table;
    auto abc = table.get(cstring("abc"));
    ASSERT(abc != table.get(cstring("def")));
    ASSERT_EQUAL(abc, table.get(cstring("abc")));
}