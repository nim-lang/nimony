# A discarded `var T` result must not keep `b` borrowed: reading fields out of
# `b` afterwards (copying a ref / an object with a destructor) is fine.

import std/syncio

type
  Data = ref object
    x: int
  Input = object
    s: string
  Builder = object
    n: int
    data: Data
    input: Input

proc beginNode(b: var Builder): var Builder {.discardable.} =
  inc b.n
  b

proc build(b: var Builder) =
  discard b.beginNode()
  let d = b.data
  let input = b.input
  echo d.x, " ", input.s

var b = Builder(data: Data(x: 1), input: Input(s: "a"))
build(b)
