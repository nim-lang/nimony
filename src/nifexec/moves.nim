#
#           nifexec — the "execute" step of the native backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Whether a stopped program is at a place where a global can move.
##
## It is when nothing refers to the old place any more: no register, no word of a
## stack, no other global and nothing on the heap points into it, and no old code
## that can still run mentions it, or a type that got another layout. `nifasm` says
## what a proc mentions after which instruction (`core/liveuses` there).
##
## Every word that may be in use (`nifasm/image/framewalk`) is taken for an address, so
## a number can be mistaken for one. That makes a reload wait or be refused without
## need. An address that the program hides is missed: `doc/live_reload.md` says where.

import std / [tables, algorithm]
import "../nifasm/core" / livestate

type
  OldCode* = object
    ## A superseded version of a proc.
    start*, stop*: uint64
    digest*, name*: string
    passive*: string          ## the `.passive` proc it is a state of, "": of none
    uses*: LiveUses
    frame*: seq[FrameRow]
    next*: uint64             ## the version that callers of this one get; 0: this one
    generation*: int
  Loop* = object
    ## Who comes to the start of this one goes on with the one that is entered at `next`.
    ## `enter`: where this one is entered.
    enter*, start*, stop*, next*: uint64
    generation*: int          ## of the version that `next` belongs to
  Move* = object
    ## A global whose type has another layout now.
    old*, new*: uint64
    size*: int
    parts*: seq[(int, int, int)]
    name*: string
  Checker* = object
    code: seq[OldCode]                        ## by address
    loops: Table[uint64, seq[Loop]]           ## start of an old proc -> its loops
    enters: Table[uint64, uint64]             ## where one of them is entered -> its `next`
    names: Table[(int, string), uint64]       ## generation, proc -> start
    gone: Table[string, bool]                 ## the types and globals that change
    moves: seq[Move]
    low, high: uint64                         ## of what is worth a closer look
    visited: Table[uint64, bool]

proc find(c: Checker; address: uint64): int =
  ## The old proc `address` is in, or -1.
  var lo = 0
  var hi = c.code.len
  while lo < hi:
    let mid = (lo + hi) div 2
    if c.code[mid].start <= address: lo = mid + 1
    else: hi = mid
  if lo > 0 and address < c.code[lo-1].stop: lo - 1 else: -1

proc initChecker*(code: seq[OldCode]; moves: seq[Move]; types: seq[string];
                  loops: seq[Loop] = @[]): Checker =
  result = Checker(code: code, moves: moves, low: high(uint64), high: 0)
  result.code.sort(proc (a, b: OldCode): int = cmp(a.start, b.start))
  for c in code:
    result.names[(c.generation, c.name)] = c.start
    result.low = min(result.low, c.start)
    result.high = max(result.high, c.stop)
  for m in moves:
    result.gone[m.name] = true
    result.low = min(result.low, m.old)
    result.high = max(result.high, m.old + uint64(m.size))
  for t in types: result.gone[t] = true
  for l in loops:
    let i = find(result, l.start)
    if i >= 0:
      result.loops.mgetOrPut(result.code[i].start, @[]).add l
      result.enters[l.enter] = l.next

proc shown*(c: OldCode): string =
  ## What to call it when talking to the user, whose source has no states.
  if c.passive.len > 0: c.passive else: c.name

proc earliest*(c: OldCode; at: int): int =
  ## The first instruction that can still run when `c` goes on from `at`: a loop around that
  ## comes back to its start.
  result = at
  for (first, stop) in c.uses.loops:
    if first <= at and at <= stop: result = min(result, first)

proc sees(c: var Checker; i: int; at: int): tuple[user: int, what: string] =
  ## What is in the way when the proc `i` goes on from `at`, "" if nothing, and
  ## who uses it: `i` or a proc that gets called from there.
  result = (i, "")
  let start = earliest(c.code[i], at)
  let names = c.code[i].uses.names
  for (stop, name) in names:
    if stop <= start: continue
    if c.gone.hasKey(name):
      return (i, name)
    # A call lands in new code, unless there is none that could take it.
    var callee = c.names.getOrDefault((c.code[i].generation, name))
    while callee != 0:
      let k = find(c, callee)
      if k < 0: break
      if c.code[k].next != 0: callee = c.code[k].next
      else:
        if not c.visited.hasKeyOrPut(c.code[k].start, true):
          result = sees(c, k, -1)
          if result.what.len > 0: return
        break
  # The next round of a loop is in the next version, which can be old by now, too.
  for l in c.loops.getOrDefault(c.code[i].start):
    if int(l.stop - c.code[i].start) < start: continue
    var next = l.next
    while c.enters.hasKey(next): next = c.enters.getOrDefault(next)
    let k = find(c, next)
    if k >= 0:
      result = sees(c, k, int(next - c.code[k].start))
      if result.what.len > 0: return
  result = (i, "")

proc waiting(c: Checker; i: int; address: uint64): int =
  ## The address of a closure or a suspended call is the start of a proc. The old proc
  ## it goes on in: the last version, or -1 if that is not old.
  result = if address == c.code[i].start: i else: -1
  while result >= 0 and c.code[result].next != 0: result = find(c, c.code[result].next)

proc whenResumed(c: var Checker; i: int): string =
  ## What is in the way because the proc `i` waits to be run.
  let (user, what) = sees(c, i, -1)
  if what.len == 0: return ""
  result = (if c.code[i].passive.len > 0:
              "a suspended call of `" & c.code[i].passive & "` can still go on in its old version"
            else: "`" & c.code[i].name & "` can still be called in its old version")
  if user != i: result.add ", which gets to `" & shown(c.code[user]) & "`"
  result.add ", which uses `" & what & "`"

proc onStack*(c: var Checker; words: seq[uint64]): string =
  ## `words`: the registers and what is in use of the stacks. "" if a global can move as far as they
  ## are concerned.
  c.visited.clear
  result = ""
  for w in words:
    if w < c.low or w >= c.high: continue
    for m in c.moves:
      if w >= m.old and w < m.old + uint64(m.size):
        return "a proc that is being executed holds a pointer to `" & m.name & "`"
    let i = find(c, w)
    if i >= 0:
      let last = waiting(c, i, w)
      if last >= 0: result = whenResumed(c, last)
      elif w == c.code[i].start: discard "whoever calls it or is about to start it gets the new version"
      else:
        let (user, what) = sees(c, i, int(w - c.code[i].start))
        if what.len > 0:
          result = "`" & shown(c.code[user]) & "` is being executed and goes on to use `" & what & "`"
      if result.len > 0: return

proc inMemory*(c: var Checker; words: openArray[uint64]): string =
  ## The same for the heap and the globals.
  result = ""
  for w in words:
    if w < c.low or w >= c.high: continue
    for m in c.moves:
      if w >= m.old and w < m.old + uint64(m.size):
        return "there is a pointer to `" & m.name & "` in memory"
    let i = find(c, w)
    let last = if i >= 0: waiting(c, i, w) else: -1
    if last >= 0:
      result = whenResumed(c, last)
      if result.len > 0: return
