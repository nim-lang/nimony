# `nil`, `unchecked` and `not nil` on an imported alias of `pointer`/`cstring`
import std/syncio

type
  ConstVoid {.importc: "const void*", nodecl.} = pointer
  ConstStr {.importc: "const char*", nodecl.} = cstring
  HeaderPtr {.importc: "void*", header: "<stddef.h>".} = pointer
  MaybeVoid = nil ConstVoid
  Holder = object
    p: nil ConstVoid
    s: nil ConstStr

proc isNilPtr(a: nil ConstVoid): bool = a == nil
proc isNilStr(a: nil ConstStr): bool = a == nil
proc isNilHeader(a: nil HeaderPtr): bool = a == nil
proc isNilUnchecked(a: unchecked ConstVoid): bool = a == nil
proc take(a: ConstVoid not nil): string = "taken"
proc none(): nil ConstVoid = nil

var i = 3
var p: nil ConstVoid = nil
var m: MaybeVoid = nil
let h = Holder(p: nil, s: nil)
echo isNilPtr(nil), " ", isNilPtr(p), " ", isNilPtr(m), " ", isNilPtr(none()), " ", isNilPtr(h.p)
echo isNilPtr(addr i), " ", isNilPtr(cast[ConstVoid](addr i))
echo isNilStr(nil), " ", isNilStr(h.s), " ", isNilStr("abc")
echo isNilHeader(nil), " ", isNilUnchecked(p), " ", take(cast[ConstVoid](addr i))
