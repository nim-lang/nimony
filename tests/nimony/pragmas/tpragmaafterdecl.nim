# What starts the line after a declaration is a statement of its own unless it
# is indented: a pragma, `[` or `{` there is not part of the declaration.
import std/syncio

type E1 = enum a1, b1
{.push inline.}
proc f(): int = 3
{.pop.}
echo ord(b1), f()

{.push inline.}
type
  E2 = enum
    a2
    b2
{.pop.}
echo ord(b2)

type E3 = enum a3 = 2, b3
{.emit: "/* x */".}
echo ord(b3)

proc local() =
  type E4 = enum a4, b4
  {.cast(noSideEffect).}:
    echo ord(b4)
local()

# indented, the pragma is the field's
type E5 = enum
  a5
    {.deprecated.}
  b5
    {.deprecated.}
echo ord(E5.high)

proc show(x: array[2, int]) = echo x[1]
proc show(x: set[char]) = echo card(x)

proc fwd1
[1, 2].show()
proc fwd2
{'a', 'b', 'c'}.show()
proc fwd1 = echo "fwd1"
proc fwd2 = echo "fwd2"
fwd1()
fwd2()

echo compiles((block:
  type T
  {.push inline.}
  {.pop.}
  type U
  [3, 4].show()
  1))
