# nimony#3428: a `template p {.pragma.}` in call syntax, and on a
# module-level type (whose pragmas are checked before the template is declared)

import std/syncio

template serde(args: varargs[untyped]) {.pragma.}
template plain() {.pragma.}

type
  Row = object
    a {.serde(rename = "b").}: int
    c {.serde("d").}: int
  Typed {.serde(rename = "t").} = object
    x: int
  Bare {.plain.} = object
    y: int
  NoArgs {.serde.} = object
    z: int

proc f(): int {.serde(rename = "b").} = 1
proc g(): int {.plain, serde("x", 2).} = 2
proc h(x: cint): cint {.importc("abs"), header: "<stdlib.h>".}

echo Row(a: 1, c: 2).a
echo f(), " ", g()
echo Typed(x: 3).x, " ", Bare(y: 4).y, " ", NoArgs(z: 5).z
echo h(-6)
