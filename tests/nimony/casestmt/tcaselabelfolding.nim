## `of` labels are constant-*expressions*, not only literals: they are folded
## before the exhaustiveness check and before the backends see them, which used
## to leave e.g. `pred('Q')` in the tree as a `(sub 'Q' 1)` the C backend then
## rejected with "expected valid `of` value".

import std/assertions

type E = enum
  eA, eB, eC, eD

const K = 3

func fchar(c: char): int =
  case c
  of 'A'..pred('Q'): 1
  of succ('Q')..'Z': 2
  of 'Q': 3
  else: 0

func fint(x: int): int =
  case x
  of 1+1: 10
  of 5..K+7: 20
  of 100: 30
  else: 0

func fenum(e: E): int =
  case e
  of eA..pred(eC): 1
  of eC, succ(eC): 2

func fstr(s: string): int =
  case s
  of "a" & "b": 1
  of "c": 2
  else: 0

assert fchar('A') == 1
assert fchar('B') == 1
assert fchar('P') == 1
assert fchar('R') == 2
assert fchar('Z') == 2
assert fchar('Q') == 3
assert fchar('z') == 0

assert fint(2) == 10
assert fint(5) == 20
assert fint(10) == 20
assert fint(11) == 0
assert fint(100) == 30

assert fenum(eA) == 1
assert fenum(eB) == 1
assert fenum(eC) == 2
assert fenum(eD) == 2

assert fstr("ab") == 1
assert fstr("c") == 2
assert fstr("zz") == 0

# A call evaluates to an enum value, or to a value of a range or distinct type.
type
  Dist = distinct int
  Rec = object
    num: Natural
    en: E

func same(e: E): E = e
func nat(x: Natural): Natural = x
func dist(x: int): Dist = Dist(x)
func rec(): Rec = Rec(num: 9, en: eD)
func someE(): set[E] = {eA, eB}

func fcallenum(e: E): int =
  case e
  of someE(): 1
  of same(eC): 2
  of rec().en: 3

func fcallint(x: int): int =
  case x
  of nat(3): 1
  of int(dist(4)): 2
  of nat(5)..nat(7): 3
  of rec().num: 4
  else: 0

assert fcallenum(eB) == 1
assert fcallenum(eC) == 2
assert fcallenum(eD) == 3

assert fcallint(3) == 1
assert fcallint(4) == 2
assert fcallint(6) == 3
assert fcallint(9) == 4
assert fcallint(8) == 0

var perE: array[eA..same(eC), int]
assert perE.len == 3
when not (same(eB) == eB and nat(3) == 3):
  {.error: "a call in a `when` condition is not folded".}
