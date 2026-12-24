# `{.cast(pragma).}:` blocks in an untyped body.
import std/syncio

let noSideEffect = "a variable" # does not hide the pragma

template unused() {.untyped.} =
  {.cast(uncheckedAccess).}:
    discard

template say(s: string) {.untyped.} =
  {.cast(noSideEffect).}:
    echo s, ", ", noSideEffect

func pure() =
  say "template"
pure()

func generic[T](x: T) {.untyped.} =
  {.cast(noSideEffect), cast(uncheckedAssign).}:
    echo "generic ", x
generic(1)
