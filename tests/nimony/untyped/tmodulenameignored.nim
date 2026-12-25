# An `untyped` argument is checked before the template is known, and what comes
# out is dropped. Code in it that assigns to the name of a module is an error
# there, and nothing to the program.
import std / [syncio, strutils]

proc show(a: int; b: string) = discard

template ignore(body: untyped) = echo "ignored"

ignore:
  show 1: strutils = 3

echo strutils.toUpperAscii("used")
