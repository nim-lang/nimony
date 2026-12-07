# A declaration in a call argument is in scope after the call when the call
# emits it (`(;)` opens no scope), and it is declared once (llms#134).
import std / [syncio, macros]

proc f(x: int): int = x
template t(v: untyped): untyped = v
template tt(x: int): int = x
template mixed(x: int; y: untyped): int = x
macro id(x: untyped): untyped = x

# a magic's operand is checked once: no "attempt to redeclare"
proc p() =
  echo static(f((let s = 1; s)) + 1)
  echo static(f((let s = 1; s)) + 1)
p()

# emitted through an untyped template, a typed template, a macro
echo t(f((let a = 1; a))), a
echo tt((let b = 2; b)), b
echo id(f((let c = 3; c))), c
echo mixed((let d = 4; d), 0), d

# emitted as a dot call's receiver
echo (let e = 5; e).f, e

# an injected namesake in the expansion wins over the re-emitted argument
template inj(x: int; body: untyped) =
  block:
    let it {.inject.} = 3
    echo x
    body
proc pinj() =
  inj((let it = 1; it)):
    echo it
pinj()

# a const declared in a typed argument
proc pc() =
  echo tt((const k = 3; k))
  echo k
pc()

proc gp[T](v: T): int =
  result = tt((let g = 6; g)) + g
echo gp(1), gp("x")
