# Module-level values of a `distinct cstring`, plain and with an imported C
# name, made from string literals. C back end only: see const/tdistinctcstring.
import std/syncio

type
  Dist = distinct cstring
  ConstChar {.importc: "const char*", nodecl.} = distinct cstring

let d = Dist("xy")
let c = ConstChar("imported")
echo cstring(d)
echo cstring(c)
