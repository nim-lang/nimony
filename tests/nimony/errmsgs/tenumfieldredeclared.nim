# A field that an enum declares twice is reported, and the code that walks the
# fields of the enum does not stumble over the error (issue #3833).
type
  A = enum
    aa, bb, aa

var a = bb
case a
of aa: discard
of bb: discard

case a
of aa: discard

for x in low(A)..high(A): discard

type
  O = object
    case k: A
    of aa: x: int
    of bb: discard
