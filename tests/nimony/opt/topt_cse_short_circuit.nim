# CSE must not hoist a load out of a short-circuited operand.
#
# Repro:   bin/nimony c -r -d:danger tests/nimony/opt/topt_cse_short_circuit.nim
# Expected (see .output): 1
#
# `c.owner != nil and c.owner.p != nil` guards the second conjunct with the
# first, so `c.owner.p` must not be evaluated when `c.owner` is nil. Shoggoth's
# CSE recorded that load as a candidate on its first occurrence and hoisted the
# temp to the first occurrence's enclosing STATEMENT — sound for an ordinary
# sub-expression, wrong here, because the whole `if` is one statement and the
# operand it came from is not reached whenever that statement is. The condition
# came out as "load c.owner.p into t; if c.owner != nil and t != nil", i.e. a
# nil dereference on every call with a nil owner, in BOTH backends (it is a
# Leng-level rewrite). `-d:danger` because that is where shoggoth runs; with
# `SHOGGOTH_DISABLE=cse` it always printed the right answer.
#
# The shapes that matter: the guarded load appears TWICE (once in the guard,
# once in the body) so it becomes a candidate at all, and `mk` hides the nil
# from the nil-tracking analysis so the call survives to run time.

import std / syncio

type
  Inner = ref object
    v: int
  Owner = object
    p: Inner
  Cur = object
    owner: ptr Owner

func same(c: Cur; q: Inner): bool =
  if c.owner != nil and c.owner.p != nil: q == c.owner.p
  else: false

func mk(o: ptr Owner; live: bool): Cur =
  if live: Cur(owner: o) else: Cur(owner: cast[ptr Owner](0))

proc main =
  var o = Owner(p: Inner(v: 7))
  var n = 0
  for live in [true, false]:
    let c = mk(addr o, live)
    if same(c, o.p): inc n          # live: true; nil owner: false, no crash
  echo n

main()

# A guard that skips the rest of the loop body without leaving the loop (`continue`,
# `break` of an inner block, a raise caught inside the loop) is a jump to a label
# inside the loop. The load after it must not be hoisted to the pre-header.
type Obj = object
  f: int

proc skipContinue(p: ptr Obj; n: int): int {.noinline.} =
  result = 0
  var i = 0
  while i < n:
    i = i + 1
    if p == nil: continue
    result = result + p.f

proc skipBlock(p: ptr Obj; n: int): int {.noinline.} =
  result = 0
  var i = 0
  while i < n:
    i = i + 1
    block b:
      if p == nil: break b
      result = result + p.f

proc skipRaise(p: ptr Obj; n: int): int {.noinline, raises.} =
  result = 0
  var i = 0
  while i < n:
    i = i + 1
    try:
      if p == nil: raise ValueError
      result = result + p.f
    except:
      result = result + 1

# the load after the label runs every iteration: still correct
proc afterLabel(p: ptr Obj; n: int): int {.noinline.} =
  result = 0
  var i = 0
  while i < n:
    i = i + 1
    block b:
      if i == 2: break b
      result = result + 1
    result = result + p.f

proc guarded =
  let none = cast[ptr Obj](0)
  var o = Obj(f: 5)
  var r = -1
  try: r = skipRaise(none, 3)
  except: discard
  echo skipContinue(none, 3), " ", skipBlock(none, 3), " ", r
  echo skipContinue(addr o, 3), " ", afterLabel(addr o, 3)

guarded()
