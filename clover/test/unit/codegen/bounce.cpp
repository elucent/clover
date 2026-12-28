#include "clover/test/unit/helpers.h"


TEST(codegen_ball_bounce) {
    // Adapted from `bounce` Lua benchmark, viewed here: https://github.com/softdevteam/lua_benchmarking

    auto instance = COMPILE(R"(
i32 x: 74755

i32 rand():
    x = (x * 1309 + 13849) & 65535
    return x

type Ball:
    i32 x, y, vx, vy

void init(uninit Ball* ball):
    ball.x = rand() % 500
    ball.y = rand() % 500
    ball.vx = rand() % 300 - 150
    ball.vy = rand() % 300 - 150

bool bounce(Ball* ball):
    var xlim: 500, ylim: 500, bounced: false
    ball.x += ball.vx
    ball.y += ball.vy
    if ball.x > xlim:
        ball.x = xlim
        ball.vx *= -1
        bounced = true
    if ball.x < 0:
        ball.x = 0
        ball.vx *= -1
        bounced = true
    if ball.y > ylim:
        ball.y = ylim
        ball.vy *= -1
        bounced = true
    if ball.y < 0:
        ball.y = 0
        ball.vy *= -1
        bounced = true
    return bounced

u32 benchmark(u32 ticks):
    Ball[100] balls
    for i < 100:
        balls[i].init()
    var bounces: 0
    for i < ticks:
        for j < 100:
            bounces ++ if balls[j].bounce()
    return bounces
)");

    auto exec = load(instance.artifact);
    auto benchmark = lookup<i64(u32)>("benchmark(u32)u32", exec);

    ASSERT_EQUAL(benchmark(100), 2659);
}
