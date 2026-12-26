# In an untyped body a `defer`, the parts of a `try` and the condition of a
# `while` are scopes: what they declare does not leak (nimony-bugs-llms#1114).
import std/syncio

template deferred() {.untyped.} =
  let x = 1
  block:
    defer:
      let x = 5
      echo x
    echo x

template tried() {.untyped.} =
  let x = 1
  try:
    let x = 2
    echo x
  except:
    let x = 3
    echo x
  finally:
    let x = 4
    echo x
  echo x

template looped() {.untyped.} =
  let x = 1
  block:
    var i = 0
    while (let x = i + 5; x < 7):
      echo x
      inc i
    echo x

proc main() =
  deferred()
  tried()
  looped()
main()
