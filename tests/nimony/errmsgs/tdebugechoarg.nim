# `debugEcho` may print from a `func`, but its arguments keep their side effects.
import std/syncio

proc bump(): int = 1

func f(): int =
  debugEcho "f ", bump()
  1

discard f()
