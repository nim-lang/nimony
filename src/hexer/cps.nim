#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[
The pass around `coro_transform`. It runs after the
destroyer and cuts every coroutine of the module, `.passive` routines and
`.closure` iters alike, into state procs.

The example below summarises what the shared transform produces. See
`coro_transform.nim` for the full design notes; this file only narrates
the `.passive` flavour.

  iterator it(x: int): int {.closure.} =
    for i in 0..<x:
      yield i

becomes (sketch):

  type
    ItCoroutine* = object of CoroutineBase
      x, i: int
      dest: ptr int

  proc itNext(coro: ptr ItCoroutine): Continuation =
    coro.i += 1
    result = Continuation(fn: itStart, env: coro)

  proc itStart(coro: ptr ItCoroutine): Continuation =
    if coro.i < coro.x:
      result = Continuation(fn: itNext, env: coro)
    else:
      result = Continuation(fn: nil, env: nil)

  proc createItCoroutine(this: ptr ItCoroutine; x: int; dest: ptr int; caller: Continuation): Continuation =
    this[] = ItCoroutine(x: x, i: 0, dest: dest, caller: caller)
    return itStart(this)

For a passive proc:

  proc foo(x: int) {.passive.} =
    bar()
    baz()

the transformation produces a similar state-procs trio plus an init
wrapper. See `coro_transform.nim` for the full lowering rules.
]##

import std / assertions
when defined(nimony):
  {.feature: "lenientnils".}
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, programs, typenav]
import passes
include ".." / nimony / nif_annotations
import coro_transform

proc transformToCps*(pass: var Pass) =
  var n = pass.n  # Extract cursor locally
  var c = Context(thisModuleSuffix: pass.moduleSuffix,
    typeCache: createTypeCache(pass.bits), coroTypes: createTokenBuf(10),
    continuationProcImpl: generateContinuationProcImpl(),
    nextTemp: pass.nextTemp,
    ptrSize: pass.bits div 8)
  c.typeCache.openScope()
  assert n.stmtKind == StmtsS
  c.coroTypes.addParLe(n.cursorTagId, n.info) # the `(stmts` open tag
  n.into:
    while n.hasMore:
      coroTr(c, pass.dest, n)
    for (sym, start) in c.shouldPublish:
      var buf = createTokenBuf(16)
      buf.copyTree pass.dest.cursorAt(start)
      publishSignature buf, sym, 0
    for i in 0..<c.loweredTypeDecls.len:
      programs.publish(c.loweredTypeDecls[i].sym, move c.loweredTypeDecls[i].decl)
    c.coroTypes.add pass.dest # concat coroTypes and other statements
    c.coroTypes.addParRi() # close the root; its source ParRi may be elided
  swap c.coroTypes, pass.dest
  pass.nextTemp = c.nextTemp
  c.typeCache.closeScope()

when isMainModule:
  const
    inp = """ (stmts
 (proc :pa.0.slaldpees1 . . .
  (params
   (param :inp.0 . . string.0.sysvq0asl .)) .
  (pragmas
   (passive)) .
  (stmts
   (if
    (elif
     (true)
     (stmts
      (stmts
       (stmts
        (cmd ignore))
       (cmd ignore)))))))
 (cmd pa.0.slaldpees1 "abcdef")

 (proc :other.0.slaldpees1 . . .
  (params
   (param :inp.0 . . string.0.sysvq0asl .)) .
  (pragmas) .
  (stmts)
  )

 )"""
  var buf = parseFromBuffer(inp, "slaldpees1")
  # A standalone debug driver: no target, so the host's width is stated.
  var pass = Pass(n: beginRead(buf), dest: createTokenBuf(10),
                  moduleSuffix: "slaldpees1", bits: sizeof(int)*8)
  transformToCps(pass)
