## A toplevel declaration named like its own module shadows the implicit
## self-module symbol, as in Nim; it used to be "attempt to redeclare".
import std/assertions

var tselfnamedecl = 2
assert tselfnamedecl == 2
