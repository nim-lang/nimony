# A library that the program is not linked with: libm is not part of what the system
# linker gets for `-d:useLibc`, so `fdim` has to come from `dlopen`.
when defined(posix):
  import std/assertions

  const libm = when defined(macosx): "/usr/lib/libm.dylib" else: "libm.so(.6|)"

  proc fdim(x, y: cdouble): cdouble {.importc, cdecl, dynlib: libm.}

  assert fdim(5.0, 3.0) == 2.0
