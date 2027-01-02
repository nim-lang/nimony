# The C struct has more fields than the declaration names.
import std/syncio

type
  Tm {.importc: "struct tm", header: "<time.h>", incompleteStruct.} = object
    tm_mday {.importc: "tm_mday".}: int32
    tm_year {.importc: "tm_year".}: int32

proc year(t: ptr Tm): int32 = t.tm_year + 1900

var t = default(Tm)
t.tm_year = 126
echo year(addr t)
