# A declaration in an argument that the call never emits is not in scope
# after the call (llms#134).
import std / syncio

proc f(x: int): int = x

proc p1() =
  discard compiles((let a = 1; a))
  echo a

proc p2() =
  discard astToStr((let b = 1; b))
  echo b

proc p3() =
  discard ((let c = 1; c)) is int
  echo c

proc p4() =
  var x: typeof((let d = 1; d)) = 3
  echo x, d

proc p5() =
  echo static(f((let e = 1; e)))
  echo e

proc p6() =
  when f((let w = 1; w)) == 1:
    echo "w"
  echo w

proc p7() =
  var x: array[f((let n = 2; n)), int]
  var y: array[0..f((let r = 2; r)), int]
  echo x.len, y.len, n, r

template tw(x: int): int = x + x
proc p8() =
  echo tw((let t = 1; t)) # emitted twice into one scope
