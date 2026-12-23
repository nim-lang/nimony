# A declaration in a call argument is declared once (llms#134). Everything is
# inside a proc: a module-level `let` in these shapes trips the native
# backend (llms#746).
import std / [syncio, macros]

proc f(x: int): int = x
template t(v: untyped): untyped = v
template tw(x: int): int = x + x
template ct(x: untyped): bool = compiles(x)
macro id(x: untyped): untyped = x

proc p() =
  # `static` checks its operand once
  echo static(f((let s = 1; s)) + 1)
  echo static(f((let s = 1; s)) + 1)
  echo static(tw(f((let b = 2; b))))
  # an operand that is not emitted declares nothing
  echo ct((let a = 1; a))
  type T = typeof(f((let a = 1; a)))
  let a: T = 2
  echo a
  # emitted by an untyped template or a macro: in scope after the call
  echo t(f((let c = 3; c))), c
  echo id(f((let d = 4; d))), d
p()
