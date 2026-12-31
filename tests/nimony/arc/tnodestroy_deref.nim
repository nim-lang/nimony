import std/syncio

# llms#1135: `p[]` of a whole `ref` in a `.nodestroy` routine is its payload
type
  O = object
    a: int
    b: array[3, int]
  P = ref O
  Outer = ref object
    p: P
  S = ref object
    s: string

proc bump(o: var O) = o.a = o.a + 1

proc read(p: P): O {.nodestroy.} = p[]
proc write(p: P; o: O) {.nodestroy.} = p[] = o
proc passVar(p: P) {.nodestroy.} = bump(p[])
proc nested(x: Outer): int {.nodestroy.} =
  let o = x.p[]
  result = o.a + x.p[].b[2] + x.p.a
proc scalar(r: ref int): int {.nodestroy.} =
  r[] = r[] + 1
  result = r[]
proc viaPtr(p: ptr O): O {.nodestroy.} = p[]
proc reset(p: S) {.nodestroy.} =
  `=destroy`(p[])
  `=wasMoved`(p[])

proc main() =
  let p = P(a: 3, b: [1, 2, 3])
  echo read(p).a
  passVar p
  echo p.a
  write p, O(a: 50, b: [10, 20, 30])
  echo nested(Outer(p: p))
  var r: ref int
  new r
  r[] = 41
  echo scalar(r), " ", r[]
  var o = O(a: 9, b: [0, 0, 0])
  echo viaPtr(addr o).a
  let s = S(s: "a string that is long enough for the heap")
  reset s
  echo s.s.len

main()
