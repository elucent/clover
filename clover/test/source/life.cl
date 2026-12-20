use std/io, std/algo

fun life(bool[] grid, w, h):
    var prev: (new bool[w * h]) as own bool[]
    prev[:] = grid[:]

    for 0 <= y < h, for 0 <= x < w:
        var count: 0
        for max(0, x - 1) <= xx < min(w, x + 2):
            for max(0, y - 1) <= yy < min(h, y + 2) unless xx == x and yy == y:
                count ++ if prev[yy * h + xx]
        grid[y * h + x] = count == 3 or prev[y * h + x] and count == 2

fun print(bool[] grid, w, h):
    for y < h:
        print("#" if grid[y * h + x] else ".") for x < w
        println()

fun parse(bool[] grid, w, h, strings):
    for line in strings, y < |strings|, for x < |line|:
            grid[y * h + x] = line[x] == '#'.i8()

bool[81] grid: uninit
parse(grid, 9, 9, [
    "         ",
    "         ",
    "         ",
    "         ",
    "         ",
    "         ",
    " ##      ",
    "# #      ",
    "  #      "
])

life(grid, 9, 9) for i < 27
print(grid, 9, 9)   # .......##
                    # .......##
                    # .........
                    # .........
                    # .........
                    # .........
                    # .........
                    # .........
                    # .........

