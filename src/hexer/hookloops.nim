#
#
#           Hexer Compiler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[

Loops that only run trivial hooks
=================================

`seq`'s `=destroy`, `shrink` etc. contain loops like

  while i >= newLen:
    `=destroy`(s.data[i])
    dec i

For a `T` without a destructor the hook call is dropped and nothing but the
counting is left. Such a loop must go too, and here is the best place to do it:
the duplifier is the pass that knows that the hook is trivial. A later pass
sees an ordinary empty loop and would have to prove that it terminates, which
is impossible once the counter can wrap around (`newLen == low(int)`). We do
not need that proof: a counted loop over a hook exists to run the hook, so
without the hook there is no loop.

The accepted form is the one `finalir.trWhile` produces, after `desugar`:

  (loop
    (scope
      (ite <pure condition over a counter>
        (scope (<hook> ...)+ (asgn i (add|sub T i step))+)   # in any order
        (scope (jmp L)))
      (continue .)))
  (lab L)

where every counter is a local that is mentioned nowhere outside of the loop.
Everything else is rejected.

]##

include ".." / lib / nifprelude
include ".." / lib / compat2
import lifter
import ".." / finalir / finalir_model
import ".." / nimony / [nimony_model, programs, decls, typenav, typeprops]

type
  HookLoopMatcher = object
    counters: seq[SymId]
    hooks: int

proc hookOperandType*(typeCache: var TypeCache; n: Cursor): Cursor =
  ## The type whose hook the explicit hook call `n` runs.
  var n = n
  inc n
  if n.exprKind == HaddrX:
    # skips `HaddrX` to get the correct type; otherwise
    # we get a `ptr` type
    inc n
  result = skipModifier(getType(typeCache, n))

proc mentions(n: Cursor; s: SymId): int =
  ## How often `n` uses `s`; its declaration does not count.
  result = 0
  if n.kind == Symbol:
    if n.symId == s: result = 1
  elif n.kind == TagLit:
    var n = n
    n.loopInto:
      result += mentions(n, s)
      skip n

proc isPure(n: Cursor): bool =
  ## An expression without calls: evaluating it has no effect.
  case n.kind
  of Symbol, IntLit, UIntLit, CharLit, StrLit, FloatLit, DotToken:
    result = true
  of TagLit:
    if n.exprKind in {LeX, LtX, EqX, NeqX, NotX, AddX, SubX, MulX, ParX, SufX,
                      ConvX, HconvX, DotX, DerefX, HderefX, TrueX, FalseX}:
      result = true
      var n = n
      n.loopInto:
        if not isPure(n): result = false
        skip n
    else:
      result = n.typeKind in {IT, UT, CT, BoolT, FT}
  else:
    result = false

proc matchTrivialHook(m: var HookLoopMatcher; lifter: var LiftingCtx; typeCache: var TypeCache;
                      n: Cursor): bool =
  let op =
    case n.exprKind
    of DestroyX: attachedDestroy
    of WasmovedX: attachedWasMoved
    of TraceX: attachedTrace
    else: return false
  result = getHook(lifter, op, hookOperandType(typeCache, n), n.info) == NoSymId
  if result: inc m.hooks

proc matchCounterStep(m: var HookLoopMatcher; typeCache: var TypeCache; n: Cursor): bool =
  ## `(asgn i (add|sub T i step))`
  result = false
  if n.stmtKind == AsgnS:
    let dest = n.childCursor
    if dest.kind == Symbol and typeCache.getLocalInfo(dest.symId).kind == VarY:
      var value = dest
      skip value
      if value.exprKind in {AddX, SubX}:
        var operand = value.childCursor
        skip operand # type
        if operand.kind == Symbol and operand.symId == dest.symId:
          skip operand
          if operand.kind in {IntLit, UIntLit}:
            m.counters.add dest.symId
            result = true

proc matchBody(m: var HookLoopMatcher; lifter: var LiftingCtx; typeCache: var TypeCache;
               n: Cursor): bool =
  result = n.stmtKind == ScopeS
  if result:
    var n = n
    n.loopInto:
      if result:
        result = matchTrivialHook(m, lifter, typeCache, n) or matchCounterStep(m, typeCache, n)
      skip n

proc matchExit(n: Cursor; label: SymId): bool =
  ## `(scope (jmp label))`
  result = false
  if n.stmtKind == ScopeS:
    var n = n
    var i = 0
    n.loopInto:
      result = i == 0 and n.stmtKind == JmpS and n.childCursor.symId == label
      inc i
      skip n

proc matchGuard(m: var HookLoopMatcher; lifter: var LiftingCtx; typeCache: var TypeCache;
                n: Cursor; label: SymId): bool =
  ## `(ite cond body exit)`
  result = false
  if n.finalIrKind == IteV:
    let cond = n.childCursor
    var body = cond
    skip body
    var exit = body
    skip exit
    if isPure(cond) and matchBody(m, lifter, typeCache, body) and matchExit(exit, label):
      for counter in m.counters:
        if mentions(cond, counter) > 0: result = true

proc countersAreDead(m: HookLoopMatcher; loop, routine: Cursor): bool =
  result = true
  for counter in m.counters:
    if mentions(routine, counter) != mentions(loop, counter): result = false

proc isDeadHookLoop*(lifter: var LiftingCtx; typeCache: var TypeCache;
                     n, routine: Cursor): bool =
  ## Whether the statement `n` is a loop that only runs trivial hooks. If so its
  ## exit label is the next statement and the loop is the only one to jump to it.
  ## `routine` is the tree in which the loop's counters are declared.
  result = false
  if n.finalIrKind == LoopV:
    var lab = n
    skip lab
    let scope = n.childCursor
    if lab.hasMore and lab.stmtKind == LabS and scope.stmtKind == ScopeS:
      let label = lab.childCursor.symId
      var m = HookLoopMatcher(counters: @[], hooks: 0)
      var stmts = scope
      var i = 0
      stmts.loopInto:
        case i
        of 0: result = matchGuard(m, lifter, typeCache, stmts, label)
        of 1: result = result and stmts.stmtKind == ContinueS
        else: result = false
        inc i
        skip stmts
      result = result and i == 2 and m.hooks > 0 and
        mentions(routine, label) == mentions(n, label) and
        countersAreDead(m, n, routine)
