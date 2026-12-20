use std/algo

in test:
    void log(i64)
    void log(bool)
    void log(u64)
    void log(i8[])

#--- empty

var nums: [1, 2, 3, 4]
var slice: nums[4:]
for (i, n) in slice.enumerate():
    test.log(n)

#--- exactly_one

var nums: [42]
for (i, n) in nums.enumerate():
    test.log(i) # 0
    test.log(n) # 42

#--- integers

var nums: [0, 1, 2, 3]
var allEqual: true
for (i, n) in nums.enumerate():
    allEqual = false if i != n
test.log(allEqual) # true

#--- strings

var strings: ["apple", "ball", "cat", "dog"]
var lengths: [5, 4, 3, 3]
var allEqual: true
for (i, s) in strings.enumerate():
    allEqual = false if |s| != lengths[i]
test.log(allEqual) # true
