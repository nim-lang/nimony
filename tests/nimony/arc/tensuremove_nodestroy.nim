import std/syncio

# llms#610: `ensureMove` in a `.nodestroy` routine is a bitwise copy
proc put(dst: var string; src: var string) {.nodestroy.} =
  dst = ensureMove src

var a = "a"
var b = "b"
put(a, b)
echo a
