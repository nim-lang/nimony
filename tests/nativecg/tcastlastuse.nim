# Native-codegen golden (#3558): `int(txt[i])` widens a `char` local that dies
# at the conversion. arkham re-represents the value in the local's own home
# register instead of copying it into a temp first, so `f`'s loop body is
# `(add s.0 <char local>)` with no `(mov tmpN <char local>)` before it. See the
# checked-in `tcastlastuse.<target>.asm.nif`.

import std/syncio

proc f(txt: string): int {.noinline.} =
  var s = 0
  for i in 0 ..< txt.len:
    s += int(txt[i])
  result = s

var t = newString(64)
for i in 0..<64: t[i] = char(65 + i mod 26)
echo f(t)
