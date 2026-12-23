
import std / [syncio, assertions]

proc x(s: sink string) =
  let foo = ensureMove(s)
  echo foo

x("hi")

type
  Foo = object
    buf: string

func test(f: sink Foo): string =
  result = move(f.buf)

var f = Foo(buf: "1234")
assert test(f) == "1234"

# `sink`/`lent` applied to a parenthesized tuple type: as a value,
# `(int, string)` is a tuple of typedescs, not a type.
func pass(t: sink (int, string)): string =
  let (n, s) = t
  result = s & $n

func whole(t: var (int, string)): lent (int, string) = t

var p = (2, "x")
echo pass(p)
echo whole(p)[1]
