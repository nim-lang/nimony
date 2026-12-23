import std/syncio

# `inc`/`dec` on a `range`-typed location are lowered to `x = x ± y` at the
# call site (nim-lang/nimony#2855), so the caller's guards prove them.
type
  R = range[5..10]
  D = object
    a: array[3, int]
    n: range[0..2]

func guarded(n: Natural): int =
  var i: Natural = n
  if i > 0: dec i
  if i > 1: dec i, 2
  if i < 100:
    inc i
    inc i, 3
  result = i

func narrow(): int =
  # `succ`'s default step `T(1)` lies outside `5..10`; the lowering does not
  # convert the step into the range
  var r: R = 5
  inc r
  if r < 10: inc r
  if r > 5: dec r
  result = r

func field(d: var D) =
  if d.n < 2: inc d.n

func viaVar(x: var Natural) =
  if x > 0: dec x

proc gen[T: Ordinal and Comparable and Orderable](x: var T) =
  if x > T(0): dec x

var d = default(D)
field(d)
field(d)
field(d)
var p: Natural = 7
viaVar(p)
var q: Natural = 1
gen(q)
var u = 3'u8
inc u
var c = 'a'
inc c
echo guarded(3), " ", narrow(), " ", d.n, " ", p, " ", q, " ", u, " ", c

# `..` over a range up to its `high`: the loop variable never leaves `R`
var total = 0
for x in low(R)..high(R): total = total + x
for x in R(7)..R(6): total = total + 1000
echo total

# `+=` / `-=` on a `range` are proven at the call site like `inc`/`dec`
type S = range[0..10]
proc stepDown(x: var S) =
  if x > 0: x -= 1
proc stepUp(x: var S) =
  if x < 10: x += 1
var s: S = 5
stepDown(s)
stepUp(s)
stepUp(s)
echo s

# generic `SomeNumber` code keeps using the untyped bodies
proc gen2[T: SomeNumber](x: var T; y: T) =
  x += y
  x -= y
  x += y
var gi = 1
gen2(gi, 2)
var gf = 1.5
gen2(gf, 1.0)
echo gi, " ", gf
