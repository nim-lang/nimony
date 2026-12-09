# issue #2727: range-typed consts
import std/syncio
type
  D = distinct int
  R = range[0..10]
func g(): range[0..10] = 4
func g2(): R = 7
func g3(): range['a'..'z'] = 'q'
const c = g()
const c2 = g2()
const c3 = g3()
const c4: range[0..10] = 4
const c5: range['a'..'z'] = 'c'
const c6: R = c2 + 1
var x: R = c
case x
of c4: echo "four"
else: echo "other"
let arr = [1, 2, 3, 4, 5]
echo c, " ", c2, " ", c3, " ", c4, " ", c5, " ", c6, " ", x, " ", arr[c]
# a range of a subrange is a range of the subrange's base type
type
  RR = range[R(1)..R(3)]
  E = enum e0, e1, e2
  RE = range[e0..e1]
  RRE = range[RE(e1)..RE(e1)]
  G[T] = object
    x: range[T(1)..T(3)]
var rr: RR = 2
var rre: RRE = e1
var gr = G[R](x: 3)
echo rr, " ", ord(rre), " ", gr.x
