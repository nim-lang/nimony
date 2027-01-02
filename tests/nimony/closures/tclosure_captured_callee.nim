# a let holding a closure, captured and CALLED by another closure
import std/syncio

func make(): proc (): int {.closure.} =
  let inner = func (): int {.closure.} = 41
  result = proc (): int {.closure.} = inner() + 1

let f = make()
echo f()

# ... and also called directly by the routine that owns it (#343): the
# direct call reads it from the env like any other use
proc main() =
  var n = 0
  let inner = func () {.closure.} = inc n
  inner()
  let outer = proc () {.closure.} = inner()
  outer()
  echo n

proc mainVar() =
  var n = 0
  var inner = func () {.closure.} = inc n
  inner()
  let outer = proc () {.closure.} = inner()
  outer()
  let callbacks = [(inner, outer)]
  let callFirst = proc () {.closure.} = callbacks[0][0]()
  inner = func () {.closure.} = n += 10
  inner()
  outer()
  echo n
  callFirst()
  echo n

proc selected() =
  var n = 0
  var bump = func () {.closure.} = inc n
  let callbacks = [bump, bump]
  let p = addr bump
  let run = proc () {.closure.} =
    callbacks[1]()
    p[]()
  run()
  echo n

func escaping(): proc (): int {.closure.} =
  # the env is on the heap: the capturing closure escapes
  var n = 0
  let inner = func (): int {.closure.} =
    inc n
    result = n
  discard inner()
  result = proc (): int {.closure.} = inner() * 100

main()
mainVar()
selected()
let e = escaping()
echo e()
echo e()
