# Rechecking a type must preserve distinct custom pragmas in source order.
type int {.magic: Int.}

template first() {.pragma.}
template second() {.pragma.}

type
  A* {.first, second.} = object
    x* {.first, second.}: int

  B* {.second, first.} = object
    x* {.second, first.}: int

  C* {.first, packed, first, second, packed.} = object

# An attachment must not hide the bare pragma declaration marker.
template meta*() {.first, pragma.}

# The duplicate is introduced by expanding an alias, not by repeating a name.
{.pragma: both, first, second.}
proc aliased*() {.first, both.} = discard

{.push second.}
type
  PushedType* = object
  MixedType* {.first.} = object

proc pushedProc*() = discard
proc mixedProc*() {.first.} = discard
{.pop.}

type untyped {.magic: Expr.}
template tagged(x: untyped) {.pragma.}

# The explicit argument wins over the pushed default on every pass.
{.push tagged: 0.}
type
  Annotated* {.first, tagged: 42, second.} = object
  Defaulted* = object
{.pop.}

# A builtin recognized by spelling still deduplicates on a single-pass field.
{.feature: "ignoreStyle".}
type Styled* = object
  x* {.first, Cursor, second, Cursor.}: int
