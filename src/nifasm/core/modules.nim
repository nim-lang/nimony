#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The module system's bookkeeping: which foreign modules are open, which
## dynamic libraries are imported, which symbols still owe a body, and which
## generic instantiation is the canonical one.
##
## A foreign module is opened LAZILY — only its embedded NIF `.index` is read up
## front, and a declaration is parsed when a name reaches it. The parsing itself
## is `typesem.resolveForeignSym`’s job; what lives here is everything around it
## that needs no type knowledge at all.

import std / [assertions, tables, sets, os, strutils]
import nifcore, nifmodules
import "../../lib" / symparser
import context, diagnostics, cursors, sem

const
  WindowsKernelDll* = "kernel32.dll"
    ## The implicit import library of a Windows image — the one arkham binds against.

proc extractDedupKey*(s: string): string =
  ## The COMDAT key of a generic instantiation: `foo.0.Ihash.moduleSuffix` ->
  ## `foo.0.Ihash`. Every module that needs an instantiation emits its own copy,
  ## so the copies must collapse onto one definition — that is what this key is
  ## for. `""` means "not a duplicate of anything", and the symbol keeps its own
  ## definition.
  ##
  ## The key is the name minus its module suffix, and dropping the module is only
  ## sound when what remains is GLOBALLY unique. That is a property of the NAME
  ## SHAPE, and nif-spec.md owns it: a global symbol is `<ident>.<disamb>.<mod>`
  ## or `<ident>.<disamb>.<key>.<mod>`, "where `key` usually is the result from a
  ## generic instantiation". The key slot answers WHICH instantiation of
  ## `<ident>.<disamb>` this is, and because every importing module derives the
  ## same key independently, `<ident>.<disamb>.<key>` means the same thing in all
  ## of them.
  ##
  ## Which names occupy that slot is therefore NOT a question this assembler gets
  ## to answer on its own — `symparser.isInstantiation` is the toolchain's single
  ## answer, and it is nimony's too (DCE's `resolveSymbolConflicts` and
  ## `lengcgen`'s content-hashed `strlit.0.I<hash>.<mod>` key on the same rule).
  ## This module used to hand-roll a third copy of it, which is how it came to
  ## disagree: it merged a double-keyed `foo.0.Ia.Ib.mod` the shared predicate
  ## rejects. Roles that are private to one module — a closure environment, a
  ## vtable, a coroutine frame — are kept OUT of the key slot at the mint site
  ## (`symparser.derivedName` puts the tag inside the identifier: `` outer`env.0 ``),
  ## so they never reach this test at all.
  if isInstantiation(s):
    result = s[0 ..< s.rfind('.')]
  else:
    result = ""

proc dedupKeyOf*(ctx: var GenContext; s: SymId; key: var SymId): bool =
  ## `extractDedupKey` of `s`'s spelling, interned into `key`; false when `s` is
  ## not an instantiation. Every mention of a symbol asks, so the answer is
  ## computed from the string once per symbol and memoized by id.
  let i = int(uint32(s))
  if i >= ctx.dedupKeys.len: ctx.dedupKeys.setLen max(i + 1, ctx.dedupKeys.len * 2)
  if ctx.dedupKeys[i] == 0'u32:
    let k = extractDedupKey(ctx.nameOf(s))
    ctx.dedupKeys[i] = if k == "": 1'u32 else: uint32(ctx.symIdOf(k)) + 2'u32
  result = ctx.dedupKeys[i] != 1'u32
  if result: key = SymId(ctx.dedupKeys[i] - 2'u32)

proc markSymbolUsed*(ctx: var GenContext; s: SymId) =
  ## Mark a symbol as used, adding it to pending list if not yet generated.
  ## Both main module and foreign module symbols are subject to dead code elimination.
  ## Only symbols that are actually referenced (via lookupWithAutoImport) are marked as used.
  ## Handles deduplication: if symbol has a dedup key and we've seen that key before,
  ## the symbol is merged with the canonical one
  if s in ctx.generatedSymbols:
    return

  var key = default(SymId)
  if dedupKeyOf(ctx, s, key):
    # Check if we already have a canonical symbol for this key
    if key in ctx.dedupTable:
      # Already have this key, merge by using existing canonical
      return
    else:
      # First occurrence of this key, register as canonical
      ctx.dedupTable[key] = s

  # Add to pending (for both main module and foreign symbols)
  ctx.pendingSymbols.add s

proc markSymbolUsed*(ctx: var GenContext; fullName: string) =
  markSymbolUsed(ctx, ctx.symIdOf(fullName))

proc canonicalOf*(ctx: var GenContext; s: SymId): SymId =
  ## The canonical symbol `s` is merged with (for dedup merging); `s` itself if none.
  var key = default(SymId)
  if dedupKeyOf(ctx, s, key):
    result = ctx.dedupTable.getOrDefault(key, s)
  else:
    result = s

proc importOrdinal*(ctx: var GenContext; libPath: string): int =
  ## The ordinal of `libPath` in the image's import table, importing it if this is
  ## the first mention. One accessor for all three callers so a library named by
  ## the main module and by a foreign one lands in a single entry.
  for lib in ctx.imports:
    if lib.name == libPath: return lib.ordinal
  result = ctx.imports.len + 1
  ctx.imports.add ImportedLib(name: libPath, ordinal: result)

proc extprocLib*(ctx: var GenContext; n: var Cursor): string =
  ## The library an `(extproc :name "extname" "dll"? …)` binds to, consuming the
  ## optional dll operand. `""` means none: the system linker binds the symbol.
  ##
  ## Only the NAME: nothing enters the import table until the extern is called
  ## (`useExtProc`), so a declaration nothing reaches — another OS's API, after
  ## the target conditions have been folded — costs the image nothing.
  ##
  ## Every Windows extern carries it (`""` under `arkham --crt`: no library), so
  ## the decl is self-contained — which is what lets it be read anywhere, including
  ## the indexed jump `resolveForeignSym` reaches a foreign module's decls by, where
  ## no enclosing `(imp …)` is on any stack to consult. The Darwin form omits it and
  ## falls back to the module's single library.
  var libName = ""
  # `hasMore` first: the Darwin form ends right after the extern name, and a
  # cursor sitting at its scope end still reads the NEXT token's kind — a string
  # literal there (the following decl's extern name) was taken for a dll operand
  # and `inc` asserted "advancing past end of scope" (measured: nifasm on every
  # stage-1 boot tool on macOS, from `resolveForeignSym`'s indexed jump).
  var named = false
  if n.hasMore and n.kind == StrLit:
    libName = getStr(n)
    named = true
    inc n
  if named and libName.len == 0 and ctx.target.os == TargetOS.Windows:
    # `""`: no import library. The SYSTEM linker binds the symbol (libc through
    # the crt's import libraries, or a foreign object), so the image has no import
    # entry of its own for it. Only a COFF object can express that
    # (`writeCoffObject`); the PE writer refuses it.
    result = ""
  elif libName.len > 0:
    result = libName
  elif ctx.declaredLibs.len > 0:
    result = ctx.declaredLibs[0]           # Mach-O: libSystem, the only one
  elif ctx.target.os == TargetOS.Windows:
    result = WindowsKernelDll
  else:
    result = "/usr/lib/libSystem.B.dylib"

proc declareLib*(ctx: var GenContext; libPath: string) =
  ## `(imp "libPath")`: the library exists for the externs that follow. It enters
  ## the import table only once one of them is called (`useExtProc`).
  if libPath notin ctx.declaredLibs: ctx.declaredLibs.add libPath

proc useExtProc*(ctx: var GenContext; sym: sem.Symbol): int =
  ## The index into `ctx.extProcs` of the extern `sym`, binding it on its FIRST
  ## call: a GOT/IAT slot, the import-table entry of its library, and the
  ## `ExtProcInfo` the image writer binds. Every extern is resolved this way, from
  ## the main module or a foreign one alike, so the import table holds exactly the
  ## externs the reachable code calls — the same dead-code rule procs and data
  ## follow (`processReachableSymbols`).
  assert sym.kind == skExtProc
  if not sym.extUsed:
    sym.extUsed = true
    sym.gotSlot = ctx.gotSlotCount
    inc ctx.gotSlotCount
    let libOrdinal = if sym.libName.len == 0: 0 else: ctx.importOrdinal(sym.libName)
    sym.extProcIdx = ctx.extProcs.len
    ctx.extProcs.add ExtProcInfo(name: ctx.nameOf(sym.name), extName: sym.extName,
                                 libOrdinal: libOrdinal, gotSlot: sym.gotSlot,
                                 stubOffset: -1)
  result = sym.extProcIdx

proc useExtern*(ctx: var GenContext; extName: string): int =
  ## The GOT slot of an extern that only nifasm itself calls.
  result = ctx.gotSlotCount
  inc ctx.gotSlotCount
  ctx.extProcs.add ExtProcInfo(name: extName, extName: extName, gotSlot: result, stubOffset: -1)

proc openForeignModule*(ctx: var GenContext; modname: string; n: Cursor) =
  ## Open a foreign module for LAZY, on-demand symbol resolution: read just its
  ## embedded NIF `.index` (symbol → byte offset) and keep the stream open. The
  ## module's declarations are NOT parsed here — `resolveForeignSym` parses each
  ## one only when its name is actually followed (nominal typing). Idempotent.
  if ctx.modules.hasKey(modname):
    return
  var modfile = ""
  let asmnif = ctx.baseDir / modname & ".asm.nif"
  let plain = ctx.baseDir / modname & ".nif"
  if fileExists(asmnif):
    modfile = asmnif
  elif fileExists(plain):
    modfile = plain
  else:
    error("Foreign module file not found: " & modname & " (tried: " & asmnif & ", " & plain & ")", n)
    return
  let fm = nifmodules.openForeignModule(modfile)
  if not fm.hasEmbeddedIndex:
    error("Foreign module has no embedded NIF index (reindex it): " & modfile, n)
  ctx.modules[modname] = LoadedModule(foreign: fm, loaded: true)
