import std/syncio
{.feature: "lenientnils".}
type
  Aaaa {.inheritable.} = object
    vvvv: int
  Bbbb = object of Aaaa
    c: Cccc
    d: Dddd
  Cccc = object
  Dddd = object

  Holder = object
    member: ref Aaaa

func `=wasMoved`(x: var Cccc) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(v: Cccc) {.sideEffect.} =
  echo "destroying c"

func `=wasMoved`(x: var Dddd) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(v: Dddd) {.sideEffect.} =
  echo "destroying d"

func `=wasMoved`(x: var Aaaa) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(v: Aaaa) {.sideEffect.} =
  echo "destroying a ", v.vvvv

func makeHolder(vvvv: int): ref Holder =
  (ref Holder)(member: (ref Bbbb)(vvvv: vvvv))

block:
  var v = makeHolder(1)
  var v2 = makeHolder(2)

# an address-taken local keeps its `=wasMoved`/`=destroy` pair: the store
# through `p` must destroy the (empty) moved-from value, not `x` a second time
type Tracked = object
  name: string

proc `=wasMoved`(x: var Tracked) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(t: Tracked) =
  if t.name.len > 0:
    echo "destroy ", t.name

proc consume(t: sink Tracked) {.noinline.} =
  echo "consume ", t.name

proc viaAddr(tag: string) =
  var x = Tracked(name: tag & ".a")
  let p = addr x
  consume x
  p[] = Tracked(name: tag & ".b")
  echo "end"

viaAddr("m1")
