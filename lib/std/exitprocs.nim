#
#
#            Nim's Runtime Library
#        (c) Copyright 2020 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## This module allows adding hooks to program exit.

# The handler list is guarded by `gFunsLock`; the shared-global checker cannot
# see through the lock.
{.feature: "assumeSync".}

import std/locks

type
  FunKind = enum kClosure, kNoconv # extend as needed
  Fun = object
    case kind: FunKind
    of kClosure: fun1: proc () {.closure.}
    of kNoconv: fun2: proc () {.noconv.}

var
  gFunsLock: Lock
  gFuns: seq[Fun]

initLock(gFunsLock)

proc callClosures() {.nimcall.} =
  # The handlers run without the lock, so one may call `addExitProc`; a
  # handler registered that late is dropped, not run.
  var funs: seq[Fun]
  withLock gFunsLock:
    funs = move(gFuns)
  for i in countdown(funs.len-1, 0):
    let fun = funs[i]
    case fun.kind
    of kClosure: fun.fun1()
    of kNoconv: fun.fun2()

setExitProc(callClosures)

proc addExitProc*(cl: proc () {.closure.}) =
  ## Adds/registers a quit procedure. Each call to `addExitProc` registers
  ## another quit procedure. They are executed on a last-in, first-out basis.
  ##
  ## In case of an unhandled exception the exit handlers should not be called
  ## explicitly. The user may decide to do this manually though.
  withLock gFunsLock:
    gFuns.add Fun(kind: kClosure, fun1: cl)

proc addExitProc*(cl: proc() {.noconv.}) =
  ## Overload for `noconv` procs.
  withLock gFunsLock:
    gFuns.add Fun(kind: kNoconv, fun2: cl)

proc getProgramResult*(): int =
  ## Returns the exit status the generated `main` will return on normal
  ## termination.
  result = programResult

proc setProgramResult*(a: int) =
  ## Sets the exit status the generated `main` will return on normal
  ## termination.
  programResult = a
