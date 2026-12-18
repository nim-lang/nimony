import std/syncio
import std/assertions

func f(s: string): string =
  s

proc main =
  var a = f "abc"
  var b = "de"
  `=sink`(a, b)
  echo a

main()

# llms#481: a call nested in a constructor operand of an explicit hook
type
  G = object
    v: string
  Outer = object
    inner: G

proc mk(): G = G(v: "m" & $5)

proc nested =
  var g = G(v: "a")
  `=copy`(g, G(v: f(f("x"))))
  echo g.v
  var o = Outer(inner: G(v: "a"))
  `=copy`(o.inner, G(v: "x" & $3))
  echo o.inner.v
  `=sink`(g, mk())
  echo g.v
  `=sink`(g, G(v: f(f("y"))))
  echo g.v
  let h = G(v: "z")
  `=copy`(g, h)
  echo g.v, h.v

nested()

# llms#481: the same for `=destroy` and `=wasMoved`
proc gone =
  `=destroy`(G(v: f(f("tmp"))))
  var arr = ["a", "b"]
  `=wasMoved`(arr[f("0").len])
  echo arr[1].len
  `=wasMoved`(arr[f("1").len - 1])
  echo arr[0].len, arr[1].len

gone()

# llms#481: the nested operands leak nothing
proc noLeak =
  var g = G(v: "a" & $1)
  let before = getOccupiedMem()
  for i in 0..<10000:
    `=copy`(g, G(v: f(f("x" & $i))))
    `=sink`(g, G(v: f(f("y" & $i))))
    `=destroy`(G(v: f(f("t" & $i))))
  assert getOccupiedMem() - before < 1024

noLeak()

# llms#812: the call temp inside an owned constructor passed as the source of an
# explicit `=copy` is destroyed
proc mkG(): G = G(v: "payload-long-enough-for-heap-" & $7)

proc copyCtor =
  var g = G(v: "a" & $1)
  let before = getOccupiedMem()
  for i in 0..<10000:
    `=copy`(g, G(v: mkG().v))
  assert getOccupiedMem() - before < 1024

copyCtor()
