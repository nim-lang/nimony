# C knows `Wide` with another width than its Nim base type: a cast to it must
# reach C as a cast.
import std/syncio

type
  Flags = set[range[0..31]]
  Wide {.importc: "unsigned long long", nodecl.} = distinct Flags

proc width(x: Wide): cint {.importc: "sizeof", nodecl.}

var f: Flags = {}
f.incl 2
echo width(cast[Wide](f))
