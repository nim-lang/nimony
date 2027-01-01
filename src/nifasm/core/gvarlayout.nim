#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## A global's place in the data image (`.bss`/`__DATA`), apart from the lazy
## `generateSymbol` so an encoder can ask for it EARLY: the AArch64 data-base
## register (`(gpbase …)`) addresses a global as `[gp, #off]`, which needs `off`
## final when the access is encoded, not when the worklist reaches the global.

import std / [tables, sets]
import nifcore, nifmodules
import context, sem, typesem, modules, decls, tagpool, stackslots, cursors, relocs, livestate, diagnostics

include compat2   # getOrQuit on host Nim

proc symDecl*(ctx: var GenContext; sym: Symbol): Cursor =
  ## `sym`'s declaration node, in its own module or a foreign one.
  let m = ctx.modules.getOrQuit(sym.moduleName)
  let fm = m.foreign
  if sym.isForeign and fm != nil:
    result = getDecl(fm, ctx.nameOf(sym.name), asmTags, ctx.pool)
  else:
    result = cursorAt(m.buf, sym.declStart)

proc isZeroInit(lc: Local): bool {.inline.} =
  not lc.hasVal or (lc.val.kind == IntLit and getInt(lc.val) == 0)

proc bindingOf*(gvar: Cursor): string =
  ## The external proc a global starts out bound to, if any.
  var n = gvar
  let lc = takeLocal(n)
  if lc.hasVal and lc.val.kind == Symbol: bindingOf(symName(lc.val))
  else: ""

const EagerMaxBytes = 16
  ## Largest global `layoutGvarNow` places early. An early one cannot go to the
  ## ELF zero region, so a zero arena laid out early would land on disk; a scalar
  ## costs at most these few bytes of file.

proc staticAddrTarget*(ctx: var GenContext; n: Cursor): Symbol =
  ## The symbol `n`, whose address static data holds, marked as used. One that no
  ## module declares has no address: skipping it would leave a nil in the image.
  result = lookupWithAutoImport(ctx, ctx.scope, getSymId(n), n)
  if result == nil:
    error("`" & getSym(n) & "` is not declared for this target, so static data " &
          "cannot hold its address", n)

proc layoutGvar*(ctx: var GenContext; sym: Symbol; n: Cursor; allowSink: bool) =
  ## Give `sym` its `.bss` byte offset (`sym.size`) and record its initializer.
  ## `allowSink`: a zero global may go to the ELF zero region, whose offsets stay
  ## region-relative until `placeZeroGvars`, so an early (encode-time) layout
  ## passes false.
  # Allocate space in .bss section
  let size = stackslots.alignedSize(sym.typ)
  let align = asmSizeOf(sym.typ)
  # `takeLocal` bounds the decl and exposes the optional value via `hasVal`.
  var dn = n
  let lc = takeLocal(dn)
  let labId = ctx.bssBuf.createLabel()
  sym.offset = int(labId)
  ctx.bssBuf.defineLabel(labId)
  if ctx.live.patching:
    let name = liveName(ctx.nameOf(sym.name))
    if ctx.live.gvars.hasKey(name):
      let was = ctx.live.gvars.getOrQuit(name)
      var move = LiveMove()
      let binds = bindingOf(n)
      if binds.len > 0 and binds != was.binds:
        # The source now takes the proc from another library, or another proc. It gets a
        # new place, so its first call binds it; the old code goes on with the old one.
        ctx.live.notes.add "`" & name & "` is another external proc now: its next call loads it"
      elif isStill(sym.typ, was.typ) or not moveOf(name, was, sym.typ, move):
        # Alive in the running program: same address, and its initializer has long
        # been applied.
        sym.size = was.off
        return
      else:
        # It gets a new place, laid out and initialized like that of a new one. Then
        # the value it has moves there.
        move.unset = not lc.hasVal
        ctx.live.moves.add move
    elif not lc.hasVal: ctx.live.unset.add name
  if allowSink and ctx.sinkZeroGvars and isZeroInit(lc):
    # A zero global goes to the zero region, which `placeZeroGvars` puts
    # above every initialized byte: the file then stops at the last
    # initialized global and the loader zero-fills the rest (#277). Its
    # `sym.size` is region-relative until then. The type's natural
    # alignment, not its size: a 1 MiB arena must not 1 MiB-align the
    # region; 16 for anything that large keeps SSE access aligned.
    let zalign = if size >= 16: max(asmAlignOf(sym.typ), 16)
                 else: asmAlignOf(sym.typ)
    if zalign > 1:
      ctx.bssZeroOffset = (ctx.bssZeroOffset + zalign - 1) and not (zalign - 1)
    ctx.bssZeroAlign = max(ctx.bssZeroAlign, zalign)
    sym.size = ctx.bssZeroOffset
    ctx.bssZeroSyms.add sym
    sym.inZeroRegion = true
    ctx.bssZeroOffset += size
    return
  if align > 1:
    ctx.bssOffset = (ctx.bssOffset + align - 1) and not (align - 1)
  sym.size = ctx.bssOffset      # byte offset within .bss (for arm64 adrp+add)
  # A constant-scalar initializer (arkham emits its bits as the gvar's value
  # in `(gvar :name type value?)`): record it so writeElf writes the value into
  # the (writable) .bss image.
  if lc.hasVal and lc.val.kind == IntLit:
    ctx.bssInits.add (off: sym.size.int64, val: getInt(lc.val),
                      size: asmSizeOf(sym.typ))
  elif lc.hasVal and lc.val.kind == Symbol:
    # Symbol-address initializer (a function-pointer hook, or a gvar pointing
    # at another global). Resolve+mark the target (so its body/storage is
    # generated) and record the slot for address baking in writeElf.
    let initSym = staticAddrTarget(ctx, lc.val)
    ctx.bssSymInits.add (off: sym.size.int64, sym: initSym,
                         size: asmSizeOf(sym.typ))
  elif lc.hasVal and lc.val.kind == StrLit:
    # An AGGREGATE constant initializer — an object/array constructor or a
    # string, laid out by arkham's `constToBytes` as the raw little-endian
    # bytes of the value. Fill the writable image byte-wise, exactly like a
    # `dataConst` rodata blob; zero bytes are already zero in the image.
    # Trailing `(reloc <off> <sym>)` children name the fields holding a
    # symbol ADDRESS, which only the final layout knows — same treatment as
    # the scalar symbol case above, one entry per field.
    let s = getStr(lc.val)
    for i, ch in s:
      if ch != '\0':
        ctx.bssInits.add (off: int64(sym.size + i), val: int64(ch), size: 1)
    var rc = n                            # (gvar :name type "bytes" (reloc …)*)
    into rc:
      skip rc                             # name
      skip rc                             # type
      skip rc                             # the byte blob
      while rc.hasMore:
        var relc = rc
        into relc:
          let blobOff = getInt(relc); skip relc
          let tsym = staticAddrTarget(ctx, relc)
          skip relc                       # past the target symbol
          # One WORD, matching the placeholder arkham reserved — the same
          # rule as the rodata relocation above.
          ctx.bssSymInits.add (off: int64(sym.size) + blobOff, sym: tsym,
                               size: asmWordSize())
        skip rc
  ctx.bssOffset += size

proc layoutGvarNow*(ctx: var GenContext; sym: Symbol): bool =
  ## Lay `sym` out now unless the worklist already did. True when `sym.size` is a
  ## FINAL `.bss` offset — false for a global sitting in the ELF zero region
  ## (region-relative until the image is written) or one this module cannot read.
  if sym.name notin ctx.generatedSymbols:
    if sym.moduleName notin ctx.modules: return false
    let n = symDecl(ctx, sym)
    if stackslots.alignedSize(sym.typ) > EagerMaxBytes and ctx.sinkZeroGvars:
      var dn = n
      if isZeroInit(takeLocal(dn)): return false   # the worklist sinks it
    ctx.generatedSymbols.incl sym.name
    let saved = ctx.scope
    ctx.scope = ctx.rootScope                  # as the worklist would see it
    layoutGvar(ctx, sym, n, allowSink = false)
    ctx.scope = saved
  result = not sym.inZeroRegion
