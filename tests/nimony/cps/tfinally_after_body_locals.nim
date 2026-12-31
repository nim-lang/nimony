# As exceptions/tfinally_after_body_locals.nim, for coroutines: a `.passive`
# proc, and iterators whose loop is left early. An inner loop is closed before
# the `finally` around it runs.
{.feature: "canraise".}
import std/syncio

type Res = object
  s: string
proc `=destroy`(r: Res) =
  if r.s.len > 0: echo "  close ", r.s
  `=destroy`(r.s)
proc `=wasMoved`(r: var Res) = `=wasMoved`(r.s)
proc `=copy`(dest: var Res; src: Res) {.error.}
proc open(s: string): Res = Res(s: s)

proc idle(x: int): int {.passive, sideEffect.} = x + 1
proc fail(x: int) {.passive, raises, sideEffect.} =
  if x > 0: raise ValueError

iterator pinner(k: int): int {.passive, sideEffect.} =
  try:
    var a {.used.} = open("a")
    yield 1
    if k == 1: return
    var b {.used.} = open("b")
    yield 2
  finally: echo "  pinner finally ", idle(k)
iterator pouter(k: int): int {.passive, sideEffect.} =
  try:
    var o {.used.} = open("o")
    for x in pinner(k): yield x * 10
  finally: echo "  pouter finally"
iterator cinner(k: int): int {.closure, sideEffect.} =
  try:
    var a {.used.} = open("a")
    yield 1
    if k == 1: return
    var b {.used.} = open("b")
    yield 2
  finally: echo "  cinner finally"
iterator couter(k: int): int {.closure, sideEffect.} =
  try:
    var o {.used.} = open("o")
    for x in cinner(k): yield x * 10
  finally: echo "  couter finally"

echo "passive iterator"
for x in pouter(0):
  echo x
  if x == 20: break
for x in pouter(1): echo x
echo "closure iterator"
for x in couter(0):
  echo x
  if x == 20: break
for x in couter(1): echo x

proc passiveProc(k: int): string {.passive, raises, sideEffect.} =
  result = "none"
  try:
    var a {.used.} = open("a")
    try:
      var b = open("b" & $idle(1))
      if k == 1: return b.s & "!"
      if k == 2: fail(1)
      echo "  body ", idle(2)
    finally: echo "  inner finally ", idle(3)
  finally: echo "  outer finally ", result, " ", idle(4)
proc drive(k: int) {.passive, sideEffect.} =
  try:
    let r = passiveProc(k)
    echo "  -> ", r
  except ErrorCode as e: echo "  caught ", e
for k in 0..2:
  echo "passive proc ", k
  drive(k)
