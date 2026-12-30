#
#           nifexec — system calls under Nim and Nimony
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## What `child_linux` and `child_macos` need to compile with both compilers. A
## failed call is a negative number here, the error with its sign changed, as `pcall`
## of Nimony's `std/posix` has it.

import std / [posix, parseutils, syncio]

when defined(nimony):
  {.feature: "lenientnils".}
  type ExecArgs* = CCharArray
else:
  import std / os
  type ExecArgs* = cstringArray
  when defined(macosx):
    type SpawnAttr* = Tposix_spawnattr

  template toCString*(s: var string): cstring = cstring(s)

  template pcall*(x: untyped): clong =
    let r = clong(x)
    if r < 0: clong(-errno) else: r

  const
    LOCK_SH* = cint(1)
    LOCK_EX* = cint(2)
    LOCK_NB* = cint(4)
  proc flock*(fd: cint; operation: cint): cint {.importc, header: "<sys/file.h>", sideEffect.}

proc errorText*(r: clong): string =
  ## `r`: of a call that failed.
  when defined(nimony):
    result = $strerror(cint(-r))
  else: result = osErrorMsg(OSErrorCode(-r))

proc hexNumber*(s: string): uint64 =
  ## `s`: without a prefix, from the kernel.
  var n: BiggestUInt = 0
  if parseHex(s, n) != s.len or s.len == 0: quit "nifexec: not a number: " & s
  result = uint64(n)

type
  ArgList* = object
    ## The arguments of a program to be.
    texts: seq[string]
    pointers: seq[pointer]

proc initArgList*(exe: string; args: seq[string]): ArgList =
  result = ArgList(texts: @[exe], pointers: @[])
  for a in args: result.texts.add a
  for i in 0 ..< result.texts.len: result.pointers.add result.texts[i].toCString
  result.pointers.add nil

proc raw*(a: var ArgList): ExecArgs =
  ## Valid as long as `a` is there.
  cast[ExecArgs](addr a.pointers[0])  # cast: `char**` is what the call takes; these are its pointers
