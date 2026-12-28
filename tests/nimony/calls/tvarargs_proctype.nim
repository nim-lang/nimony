import std/syncio

# `proc (xs: varargs[T])` and `proc (xs: openArray[T])` are different types: a
# call through the first one takes any number of arguments.
proc name(xs: openArray[int]): string = "openArray"
proc name(xs: varargs[int]): string = "varargs"

let view: proc (xs: openArray[int]): string {.nimcall.} = name
let slot: proc (xs: varargs[int]): string {.nimcall.} = name
echo view([1, 2]), " ", slot(1, 2), " ", slot()

proc apply(p: proc (xs: openArray[int]): string {.nimcall.}): string = p([1, 2, 3])
proc apply(p: proc (xs: varargs[int]): string {.nimcall.}): string = p(4, 5)
proc count(xs: varargs[int]): string = "varargs " & $xs.len
proc countView(xs: openArray[int]): string = "openArray " & $xs.len
echo apply(count), ", ", apply(countView)
echo typeof(count) is typeof(countView)
