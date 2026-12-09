# A `static set` generic argument is a set value: the order and spelling of
# its elements do not change the type it instantiates (issue #2726).
import std/syncio

type
  E = enum
    A, B, C
  R[M: static set[E]] = object

proc f(x: R[{A, B}]): int = 1
echo f(R[{B, A}]())
echo f(R[{A..B}]())
echo f(R[{B, A, B}]())
const s = {B, A}
echo f(R[s]())

var x: R[{A, C}] = R[{C, A}]()
var y = R[{C, A}]()
x = y

proc count[S: static set[E]](x: R[S]): int = card(S)
echo count(R[{C, A}]())
echo count(x)

proc both[S: static set[E]](x, y: R[S]): bool = B in S
echo both(R[{B, C}](), R[{C, B}]())

proc h[S: static set[char]](): int = card(S)
echo h[{'b', 'a'}]()
echo h[{'a', 'b'}]()

type RI[M: static set[int8]] = object
proc fi(x: RI[{-1'i8, 2'i8}]): int = 1
echo fi(RI[{2'i8, -1'i8}]())

type RB[M: static set[bool]] = object
proc fb(x: RB[{false, true}]): int = 1
echo fb(RB[{true, false}]())

type
  Six = enum S1, S2, S3, S4, S5, S6
  R6[M: static set[Six]] = object
proc f6(x: R6[{S1..S6}]): int = 1
echo f6(R6[{S6, S5, S4, S3, S2, S1}]())
proc count6[S: static set[Six]](x: R6[S]): int = card(S)
echo count6(R6[{S6, S5, S4, S3, S2, S1}]())

# a set of a distinct element type is bound as written
type
  D = distinct uint8
  RD[M: static set[D]] = object
const kd = {D(15), D(1)}
var xd = RD[kd]()
echo "distinct"
