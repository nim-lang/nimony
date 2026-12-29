# A `seq[cstring]` const computed by the evaluation program, whose elements C
# reads. (The rest of the evaluated `cstring` consts are in `tconstcstring`.)
import std/syncio

func strlen(s: cstring): csize_t {.importc: "strlen", header: "<string.h>".}

func names(): seq[cstring] = @[cstring"a", cstring"name"]
const Names = names()

for i in 0 ..< Names.len:
  echo Names[i], " ", int(strlen(Names[i]))
