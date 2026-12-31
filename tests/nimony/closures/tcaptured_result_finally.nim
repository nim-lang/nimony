# `return x` in front of a `finally` in a routine whose `result` is captured:
# the value reaches the caller, and the `finally` sees and may change it.
{.feature: "canraise".}
import std/syncio

iterator withFinally(n: int): int {.sideEffect.} =
  try:
    for i in 0..<n: yield i
  finally: echo "  iterator finally"
iterator closureIter(n: int): int {.closure.} =
  for i in 0..<n: yield i

proc ownTry(k: int): int =
  result = 1
  let bump = proc () {.closure, sideEffect.} = result = result + 10
  try:
    bump()
    if k == 0: return 5
    bump()
  finally:
    echo "  finally ", result
proc changes(k: int): int =
  result = 1
  let bump = proc () {.closure, sideEffect.} = result = result + 10
  try:
    if k == 0: return 5
  finally: bump()
proc raising(k: int): int {.raises.} =
  result = 1
  let bump = proc () {.closure, sideEffect.} = result = result + 10
  defer: echo "  defer"
  bump()
  if k == 0: return 5
  if k == 1: raise ValueError
proc aString(): string =
  result = "s"
  let f = proc () {.closure, sideEffect.} = result.add "!"
  try:
    f()
    return
  finally: f()
proc inLoop(k: int): int =
  result = 1
  let bump = proc () {.closure, sideEffect.} = result = result + 10
  for x in withFinally(3):
    bump()
    let y = x + 40
    if x == k: return y
proc inClosureLoop(k: int): string =
  result = "r"
  let f = proc () {.closure, sideEffect.} = result.add "+"
  for x in closureIter(3):
    f()
    if x == k: return "x" & $x
proc ownResult(): int =
  # the closure has a `result` of its own
  result = 2
  let bump = proc () {.closure, sideEffect.} = result = result + 1
  let g = proc (): int {.closure, sideEffect.} =
    for x in withFinally(2):
      bump()
      if x == 1: return x + 50
    result = 0
  let r = g()
  return r * 100 + result
proc idle(x: int): int {.passive, sideEffect.} = x + 1
proc suspends(k: int): int {.passive, sideEffect.} =
  result = 1
  let bump = proc () {.closure, sideEffect.} = result = result + 10
  try:
    bump()
    let j = idle(k)
    if j == 1: return 5
    bump()
  finally:
    echo "  finally ", idle(3)

template show(call: untyped) =
  let r = call
  echo r
show ownTry(0)
show ownTry(1)
show changes(0)
show changes(1)
for k in 0..2:
  try: show raising(k)
  except: echo "caught"
show aString()
show inLoop(1)
show inLoop(9)
show inClosureLoop(1)
show inClosureLoop(9)
show ownResult()
show suspends(0)
show suspends(1)
