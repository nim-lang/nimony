# A `string` buffer is copy-on-write: a view of it is `.readonlyView` and
# cannot be passed to a `var openArray`, even from a mutable string (#2924).
proc poke(p: var openArray[char]) =
  if p.len > 0: p[0] = 'X'

var a = "a much longer string that lives on the heap"
var b = a
poke(b)
poke(toOpenArray(b))

# The view stays read-only when it is bound to a variable (#3295): the
# binding is fine, a write through it is not.
proc bound() =
  var s = "another long string that lives on the heap"
  var view = s.toOpenArray()
  let first {.used.} = view[0]
  view[0] = 'X'
  var again = view
  poke(again)
  let lview = s.toOpenArray()
  lview[1] = 'Y'
  view = s.toOpenArray() # rebinding is not a write

bound()

# A view built on top of a string's view is no more writable than it is.
proc slices(s: var string): var openArray[char] =
  result = toOpenArray(s, 0, 1)

proc sliced() =
  var s = "yet another long string that lives on the heap"
  poke(toOpenArray(s, 0, 3))

sliced()
