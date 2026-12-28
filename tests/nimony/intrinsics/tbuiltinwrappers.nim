# `importc "__builtin_*"` bit decls forward to the Nim definitions in
# `system/countbits_impl`: the frontend tags the decl with the wrapper's
# name and hexer rewrites calls to a plain call, so no backend ever sees
# a C builtin name. Operands come from runtime values so nothing folds.

import std/assertions

func pc32(x: cuint): cint {.importc: "__builtin_popcount", nodecl, noinline.}
func pc64(x: culonglong): cint {.importc: "__builtin_popcountll", nodecl, noinline.}
func lz32(x: cuint): cint {.importc: "__builtin_clz", nodecl, noinline.}
func tz64(x: culonglong): cint {.importc: "__builtin_ctzll", nodecl, noinline.}
func bs32(x: cuint): cuint {.importc: "__builtin_bswap32", nodecl, noinline.}
func bs64(x: culonglong): culonglong {.importc: "__builtin_bswap64", nodecl, noinline.}

var a = 0x12345678'u32
var b = 0x8000000000000000'u64
assert pc32(a.cuint) + pc64(b.culonglong) == 14
assert lz32(1.cuint) + lz32(0x80000000'u32.cuint) == 31
assert tz64(65536.culonglong) + tz64(1.culonglong) == 16
assert bs32(0x11223344'u32.cuint) == 0x44332211'u32.cuint
assert bs64(0x1122334455667788'u64.culonglong) == 0x8877665544332211'u64.culonglong
