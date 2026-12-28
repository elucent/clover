#include "clover/test/unit/helpers.h"


TEST(codegen_bf_interpreter) {
    auto instance = COMPILE(R"(
i8[256] input: uninit, output: uninit
i32 inputIndex: 0, outputIndex: 0

i8 getc():
    input[inputIndex ++]

void putc(i8 b):
    output[outputIndex ++] = b

void bf(char[] program, i8[] memory, i32* pointer):
    while |program| > 0, match program[0]:
        case '>':
            *pointer ++
            program = program[1:]
        case '<':
            *pointer --
            program = program[1:]
        case '+':
            memory[*pointer] ++
            program = program[1:]
        case '-':
            memory[*pointer] --
            program = program[1:]
        case '.':
            putc(memory[*pointer])
            program = program[1:]
        case ',':
            memory[*pointer] = getc()
            program = program[1:]
        case '[':
            var nesting: 0, subprogram: program
            for i < |program|:
                if program[i] == '[':
                    nesting ++
                else if program[i] == ']' and -- nesting == 0:
                    subprogram = program[1:i]
                    break
            bf(subprogram, memory, pointer) while memory[*pointer] != 0
            program = program[2 + |subprogram|:]
)");

    auto exec = load(instance.artifact);
    auto& input = *lookup<array<i8, 256>>("input", exec);
    auto& output = *lookup<array<i8, 256>>("output", exec);
    auto bf = lookup<void(slice<rune>, slice<i8>, i32*)>("bf(char[],i8[],i32*)void", exec);
    memory::fill(&input[0], 0, 256);
    memory::fill(&output[0], 0, 256);

    auto source = cstring("--[>--->->->++>-<<<<<-------]>--.>---------.>--..+++.>----.>+++++++++.<<.+++.------.<-.>>+.");
    array<rune, 256> program;
    u32 numRunes = utf8_decode(source.data(), source.size(), &program[0], 256).runes;
    ASSERT_EQUAL(numRunes, source.size());

    array<i8, 65536> memory;
    memory::fill(&memory[0], 0, 65536);
    i32 pointer = 0;
    bf({ &program[0], numRunes }, memory, &pointer);
    ASSERT_EQUAL(memory::compare(&output[0], "Hello world!", 12), 0);
}
