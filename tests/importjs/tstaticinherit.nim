# Static data of object types with a type header: the header must hold the type
# information, as in a value built at run time.
import std/syncio

type
  A {.inheritable.} = object
    a: int
  B = object of A
    b: int
  C = object of B
    c: string
  R = object of RootObj
    r: int
  Holder = object
    pre: int8
    b: B
    post: int16

method name(x: A): string {.base.} = "A" & $x.a
method name(x: B): string = "B" & $x.a & $x.b
method name(x: C): string = "C" & $x.a & $x.b & x.c

proc show(x: A) =
  echo name(x), " ", x of B, " ", x of C

const ca = A(a: 1)
let fromConst = ca
let derived = B(a: 1, b: 2)
const deep = C(a: 3, b: 4, c: "five")
let holder = Holder(pre: 6, b: B(a: 7, b: 8), post: 9)
const arr = [B(a: 10, b: 11), B(a: 12, b: 13)]
let sq = @[C(a: 14, b: 15, c: "x")]
let root = R(r: 16)

show ca
show fromConst
show derived
show deep
show holder.b
echo holder.pre, " ", holder.post
for x in arr: show x
show sq[0]
echo root.r, " ", RootObj(root) of R

proc atRunTime(k: int) =
  show C(a: k, b: 4, c: "five")
atRunTime 3
