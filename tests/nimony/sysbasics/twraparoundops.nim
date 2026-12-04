# The wraparound and unsigned-comparison operators of `system`, as in Nim 2:
# one overload per signed width, so `int` takes the `int32` or `int64` one.

import std/syncio

template check(T, lo, hi: untyped) {.untyped.} =
  var x: T = hi
  let add: T = x +% 1
  let mul: T = x *% x
  x = lo
  let sub: T = x -% 1
  x = -1
  let quo: T = x /% 2
  let rem: T = x %% 10
  echo add == lo, " ", sub == hi, " ", mul == 1, " ", quo == hi, " ", rem == 5
  echo x <% 1, " ", 1 <% x, " ", x <=% x, " ", x <=% 1, " ", x >% 1, " ", 1 >% x,
    " ", x >=% 1, " ", 1 >=% x

check int8, low(int8), high(int8)
check int16, low(int16), high(int16)
check int32, low(int32), high(int32)
check int64, low(int64), high(int64)
check int, low(int), high(int)

let a: int8 = 100'i8 +% 100
let b: int16 = 30000'i16 +% 30000
let c: int32 = 2_000_000_000'i32 +% 2_000_000_000
let d: int64 = 6_000_000_000_000_000_000'i64 *% 2
echo a, " ", b, " ", c, " ", d
echo (-3'i8) %% 7, " ", (-2'i16) /% 3, " ", (-7'i32) /% 1_000_000_000,
  " ", (-1'i64) %% 1000
