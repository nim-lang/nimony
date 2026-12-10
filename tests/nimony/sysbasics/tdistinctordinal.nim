# A `distinct` ordinal is still an `Ordinal` (Nim compat): `ord`, `low`,
# `high`, `succ`, `inc`, `case`, `set` and array indexes work on it. The
# comparison operators are declared per type, like in Nim, so it only
# compares (and iterates with `..`) once it borrows them (#2902).

import std/syncio

type
  Day = distinct int
  Slot = distinct range[0..3]

func `==`(a, b: Day): bool {.borrow.}
func `<=`(a, b: Day): bool {.borrow.}
func `<`(a, b: Day): bool {.borrow.}
template `-`(a, b: Day): Day {.borrow.}

var d = Day(3)
echo ord(d), " ", ord(succ(d)), " ", ord(low(Slot)), " ", ord(high(Slot))
inc d
echo d == Day(4), " ", d < Day(4), " ", d <= Day(4)
echo int(d - Day(1))

case d
of Day(4): echo "four"
else: echo "other"

var s: set[Slot] = {Slot(1), Slot(3)}
echo Slot(1) in s, " ", Slot(2) in s

var a: array[Slot, int]   # `default(array[Slot, int])` walks a distinct index
a[Slot(2)] = 7
echo a[Slot(2)], " ", a.len

for x in Day(1)..Day(3): echo int(x)
for x in countdown(Day(2), Day(1)): echo int(x)

# A const of a distinct enum type converts back to the enum (llms#727).
type
  ConstE = enum ceA, ceB
  ConstD = distinct ConstE

const ce = ConstD(ceB)
echo ConstE(ce)

# Converting a distinct enum back to its enum survives being checked again
# as a template argument (llms#602).
type
  ReE = enum reA, reB
  ReD = distinct ReE
  ReDD = distinct ReD

let rd = ReD(reB)
echo ord(ReE(rd)), " ", $ReE(rd), " ", ReE(rd)
let rdd = ReDD(reB)
echo ord(ReE(rdd))

# The default value of a distinct enum, explicit or implicit (llms#748).
type
  DefE = enum deA, deB
  DefD = distinct DefE
  DefO = object
    d: DefD

echo ord(DefE(default(DefD)))
let defO = DefO()
echo ord(DefE(defO.d))
let defS = newSeq[DefD](2)
echo ord(DefE(defS[1]))

# `.borrow` for a distinct enum (llms#649).
type
  BorE = enum boA, boB, boC
  BorD = distinct BorE

proc `==`(a, b: BorD): bool {.borrow.}
proc `$`(d: BorD): string {.borrow.}

echo BorD(boA) == BorD(boB), " ", BorD(boC) == BorD(boC)
echo $BorD(boB)
