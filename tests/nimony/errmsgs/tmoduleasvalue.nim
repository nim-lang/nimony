# The name of a module is not a value. The error takes the place of the symbol:
# with both in the tree the assignment had three children, and the message
# "Type mismatch", which writes the call out, stopped the compiler.
import std / strutils

proc show(a: int; b: string) = discard

show 1: strutils = 3
show 1: (addr strutils)
show 1, strutils
strutils = 3
let a = (strutils, 2)
