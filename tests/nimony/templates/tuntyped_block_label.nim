# A named block in an untyped body: its label is a declaration of the body.
import std/syncio

let lab = "outer"

template unused() {.untyped.} =
  block lab:
    break lab

template hygienic(body: untyped) {.untyped.} =
  block lab:
    body
    if true: break lab
    echo "not reached"
  echo lab

proc main() =
  block lab:
    hygienic:
      echo "body"
    hygienic:
      break lab # the label of `main`
    echo "not reached"
main()

template dirtyLabel(body: untyped) {.untyped, dirty.} =
  block quit2:
    body
    echo "not reached"

dirtyLabel:
  echo "dirty"
  break quit2

template named(name, body: untyped) {.untyped.} =
  block name:
    body
    echo "not reached"

named done:
  echo "named"
  break done

proc generic[T](x: T) {.untyped.} =
  block lab: # not the module's `lab`
    if true: break lab
    echo "not reached"
  echo x, " ", lab
generic(1)
