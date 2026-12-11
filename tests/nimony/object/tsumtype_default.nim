# A sum type's default is its first branch, with that branch's fields
# defaulted, so it satisfies `HasDefault` and works in `default`,
# `setLen`, `newSeq`, arrays and `move` (nim-lang/nimony#3423).

import std/syncio
type
  Status = object
    case
    of Running:
      discard
    of Exited:
      code: int
  Shape = object
    case
    of Circle:
      r: float
      name: string
    of Rect:
      w, h: float
  Holder = object
    s: Status
    sh: Shape
    n: int

proc fresh[T: HasDefault](): T = default(T)

proc show(s: Status): string =
  case s
  of Running(): "Running"
  of Exited(code): "Exited " & $code

proc show(s: Shape): string =
  case s
  of Circle(r, name): "Circle " & $r & " '" & name & "'"
  of Rect(w, h): "Rect"

echo show(fresh[Status]())
echo show(default(Status))
let h = default(Holder)
echo show(h.s), " ", show(h.sh), " ", h.n
let t = fresh[(int, Status)]()
echo t[0], " ", show(t[1])
var s: seq[Status] = @[Exited(code: 3)]
s.setLen(3)
echo show(s[0]), " ", show(s[2])
var s2 = newSeq[Holder](2)
echo show(s2[1].sh)
var a: array[2, Shape] = default(array[2, Shape])
echo show(a[1])
var x = Exited(code: 7)
let y = move x
echo show(y), " ", show(x)
