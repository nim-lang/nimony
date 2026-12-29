# A loop over a `.closure` iterator is closed like any local of its scope is
# destroyed: after the loop body's locals, before what is declared outside, and
# before an enclosing `finally`, which may free what the iterator borrows. An
# iterator value dropped halfway closes the loops of its body the same way, but
# runs no `finally` of its own.
import std/syncio

type Res = object
  s: string
proc `=destroy`(r: Res) =
  if r.s.len > 0: echo "  close ", r.s
  `=destroy`(r.s)
proc `=wasMoved`(r: var Res) = `=wasMoved`(r.s)
proc `=copy`(dest: var Res; src: Res) {.error.}
proc open(s: string): Res = Res(s: s)

type It = iterator (n: int): int {.closure, sideEffect.}

iterator items2(q: openArray[int]): int {.closure, sideEffect.} =
  try:
    for i in 0 ..< q.len: yield q[i]
  finally: echo "  items2 finally ", q.len, " ", q[0]
iterator inner(n: int): int {.closure, sideEffect.} =
  var a {.used.} = open("inner " & $n)
  try:
    for i in 0..<n: yield i
  finally: echo "  inner finally"
iterator outer(n: int): int {.closure, sideEffect.} =
  var a {.used.} = open("outer")
  let v: It = inner
  try:
    for x in inner(n):
      var b {.used.} = open("outer body")
      for y in v(n + 1): yield x * 10 + y
  finally: echo "  outer finally"

proc borrowed(): int =
  var q = @[11, 22, 33]
  try:
    let r {.used.} = open("r")
    for x in items2(q): return x
  finally:
    q = @[]
    echo "  finally"
  result = 0
let b = borrowed()
echo b

proc direct() =
  for x in outer(2):
    echo x
    if x == 1: break
echo "direct"
direct()

proc dropped(steps: int) =
  let it: It = outer
  var i = 0
  for x in it(2):
    echo x
    inc i
    if i == steps: break
  echo "drop"
echo "dropped"
dropped(1)
dropped(4)
echo "end"

# No `finally` on the way out: a move-only value needs no copy, also when
# `result` is captured.
type Unique = object
  s: string
proc `=destroy`(u: Unique) = `=destroy`(u.s)
proc `=wasMoved`(u: var Unique) = `=wasMoved`(u.s)
proc `=copy`(dest: var Unique; src: Unique) {.error.}
proc `=dup`(u: Unique): Unique {.error.}
proc moveOnly(k: int): Unique =
  result = Unique(s: "init")
  let f = proc () {.closure, sideEffect.} = echo "  captured ", result.s
  f()
  for x in inner(3):
    if x == k: return Unique(s: "early " & $x)
  return Unique(s: "late")
proc showUnique(k: int) =
  let u = moveOnly(k)
  echo u.s
echo "move-only"
showUnique(1)
showUnique(9)

# A `.nodestroy` routine injects no hooks, so nothing closes a loop that it
# leaves early.
iterator plain(n: int): int {.closure, sideEffect.} =
  try:
    for i in 0..<n: yield i
  finally: echo "  plain finally"
iterator passive(n: int): int {.passive, sideEffect.} =
  try:
    for i in 0..<n: yield i
  finally: echo "  passive finally"
proc noHooks(k: int) {.nodestroy, sideEffect.} =
  for x in plain(2):
    if x == k: break
  for x in passive(2):
    if x == k: break
echo "nodestroy, left early"
noHooks(0)
echo "nodestroy, run to the end"
noHooks(9)
