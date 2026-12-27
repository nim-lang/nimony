# #3485: Nimony writes the struct of a header-less `importc` type itself; its
# fields keep their Nim names there, as they do at every use.
import std/syncio

type
  Inner {.importc: "tif_inner", bycopy.} = object
    x: cint
    y {.importc: "why".}: cint
  Outer {.importc: "tif_outer", bycopy.} = object
    a: cint
    inner: Inner

  Base {.importc: "tif_base", inheritable.} = object
    b: cint
  Derived {.importc: "tif_derived".} = object of Base
    d: cint
  Plain = object of Base       # the inherited `b` is still `tif_base`'s
    p: cint

  NimBase {.inheritable.} = object
    n: cint
  FromNim {.importc: "tif_fromnim".} = object of NimBase  # `n` is not imported
    i: cint

  Kind = enum kx, ky
  Variant {.importc: "tif_variant".} = object
    tag: cint
    case k: Kind
    of kx: x: cint
    of ky: y: float

var o = Outer(a: 1, inner: Inner(x: 2, y: 3))
o.a = o.a + 3
o.inner.x = o.inner.x + 10
echo o.a, " ", o.inner.x, " ", o.inner.y
let z = default(Outer)
echo z.a, " ", z.inner.y

var d = Derived(b: 5, d: 6)
d.b = d.b + 1
echo d.b, " ", d.d

var p = Plain(b: 7, p: 8)
p.b = p.b + 1
echo p.b, " ", p.p

var f = FromNim(n: 9, i: 10)
f.n = f.n + 1
echo f.n, " ", f.i

var v = Variant(tag: 11, k: ky, y: 1.5)
echo v.tag, " ", v.y
v = Variant(tag: 12, k: kx, x: 13)
echo v.tag, " ", v.x
