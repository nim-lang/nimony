#
#           nifasm — the runtime stack-trace table
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## `.eh_frame` tells a *debugger* how to walk our stack. This tells the *program
## itself* — it is what `getStackTrace()` reads.
##
## The two could have been one: a runtime unwinder that parses DWARF CFI is a
## known quantity. It is also a few hundred lines of state machine, in the
## standard library, that must run correctly while the program is already in
## trouble. Every fact it would recover is a constant here, because of the one
## property `src/arkham/design.md` states and `dwarf.nim` already leans on: *the
## frame is fixed*. SP is lowered once by the prologue and constant until the
## epilogue, so "where is my return address" is a per-PROC number, not a per-PC
## program. One `u32` per proc replaces the interpreter.
##
## Layout — one blob, everything inside it self-relative:
##
## ```
##   Header    magic 'NTRC' | version | count | entrySize
##   Entry[]   codeOff | codeLen | cfaOff | nameOff        (sorted by codeOff)
##   names     NUL-terminated, in entry order
## ```
##
## `codeOff` and `nameOff` are byte distances **from the start of the table**, not
## addresses. That is the whole reason this needs no relocation and no load-time
## fixup: the reader gets the table's address from `lea` (RIP-relative, so it is
## right under PIE, ASLR and every base the three object formats pick) and every
## other address is that plus an offset. An absolute-pointer table would have to
## be rebased by *something* on Windows, and would be a `.reloc` section nifasm
## does not otherwise need.
##
## `cfaOff` is the DWARF CFA offset in the proc's BODY: `CFA = SP + cfaOff`, and
## the return address sits at `CFA - 8` on x86-64. It is only valid past the
## prologue — which is exactly where every frame but the innermost is, and the
## innermost frame's seed comes from a `{.naked.}` proc that has no prologue at
## all. See `lib/std/stacktraces.nim` for the walk.
##
## The reserved-symbol names below are the module's other job: every name nifasm
## defines ITSELF rather than reading out of a module lives here, so arkham can
## import one leaf module to spell them and there is one list to consult before
## adding another. The thread-local ones are `appendTlsSize`'s and
## `allocTlsSlotX64`'s, not the table's.

import std / algorithm

const
  TraceMagic* = 0x4352544E'u32   ## 'N','T','R','C' little-endian
  TraceVersion* = 1'u32
  TraceHeaderSize* = 16
  TraceEntrySize* = 16
  TraceInfoSymbol* = "arkham.traceinfo.0"
    ## The reserved label nifasm defines for the table. arkham lowers the
    ## `traceTable` intrinsic to a `lea` against it; nothing else may define it.
  TlsSizeSymbol* = "arkham.tlssize.0"
  EfiArgsSymbol* = "arkham.efiargs.0"
    ## The `.bss` cell a UEFI application's entry stub stores the firmware's two
    ## arguments in (`driver.setupEfiEntry`): ImageHandle at +0, SystemTable at +8.
    ## The reserved label for an 8-byte cell holding the size of ONE thread's
    ## thread-local block. Same shape as `TraceInfoSymbol` and for the same
    ## reason: arkham lowers the `TlsSize` intrinsic to a `lea` against it,
    ## because the number is a link-time fact — `ctx.tlsOffset` is only final
    ## once every module's tvars have been allocated. A runtime that creates a
    ## thread reads it to size that thread's block; nothing else may define it.
  TlsSizeCellBytes* = 8
  TlsSelfSymbol* = "arkham.tls.self.0"
    ## The thread-local at offset 0 of every thread's block, holding that block's
    ## own address. x86-64 can read `FS:[0]` but cannot `lea` against FS, so this
    ## is how `&threadvar` becomes a per-thread address instead of the main
    ## thread's — the same trick, and the same slot, as the psABI's TCB pointer.
    ## nifasm owns the symbol; the entry prologue fills it for the main thread and
    ## whoever creates a thread fills that thread's.
  TlsSelfSlotBytes* = 8
  TlsIndexSymbol* = "arkham.tlsindex.0"
    ## Windows only. The 8-byte `.bss` cell whose address the PE TLS directory
    ## names as `AddressOfIndex`; the loader writes this image's TLS slot number
    ## into it before any of our code runs. arkham reads it to find the block:
    ## `gs:[0x58]` is an ARRAY of per-thread block pointers, one per module with
    ## static TLS, and this is our index into it.
    ##
    ## Eight bytes for a DWORD so an ordinary 64-bit `mov` can load it: the cell
    ## starts zeroed and the loader writes only the low half, so the high half
    ## stays zero and no zero-extension is needed.
  TlsIndexCellBytes* = 8
  TebTlsPtrSymbol* = "arkham.teb.tlsptr.0"
    ## Windows only, and not a variable: the fixed TEB field at `gs:0x58`,
    ## `ThreadLocalStoragePointer`. It is spelled as a thread-local so the
    ## existing segment-operand path encodes it, and marked `gsFixedSlot` so that
    ## path picks GS and treats the offset as the TEB displacement rather than a
    ## slot in a block nifasm laid out.
  TebTlsPtrOffset* = 0x58

type
  TraceProc* = object
    ## One row, already reduced to the four numbers the runtime needs. The
    ## reduction itself lives in `dwarf.collectTraceProcs`, next to the
    ## `ProcUnwind` it reads — this module knows only the wire format, so arkham
    ## can import it for `TraceInfoSymbol` alone.
    codeOff*: int      ## proc start, as a byte position in the text image
    codeLen*: int
    cfaOff*: int       ## CFA = SP + this, anywhere past the prologue
    name*: string

proc traceTableSize*(procs: openArray[TraceProc]): int =
  ## Exactly what `encodeTraceTable` will produce. Needed separately because the
  ## table's SPACE is reserved before the layout passes run (so the label that
  ## addresses it moves with the code) while its CONTENT can only be written
  ## after them, when the proc positions are final.
  result = TraceHeaderSize + procs.len * TraceEntrySize
  for p in procs: result += p.name.len + 1

proc encodeTraceTable*(procs: openArray[TraceProc]; tableAt: int): seq[byte] =
  ## `tableAt` is the table's own byte position in the text image — the same
  ## coordinate system as `TraceProc.codeOff`, since every stored offset is a
  ## distance from the table to the thing it names.
  result = newSeqOfCap[byte](traceTableSize(procs))
  proc addU32(s: var seq[byte]; v: uint32) =
    s.add byte(v and 0xFF); s.add byte((v shr 8) and 0xFF)
    s.add byte((v shr 16) and 0xFF); s.add byte((v shr 24) and 0xFF)

  result.addU32 TraceMagic
  result.addU32 TraceVersion
  result.addU32 uint32(procs.len)
  result.addU32 uint32(TraceEntrySize)
  var nameOff = TraceHeaderSize + procs.len * TraceEntrySize
  for p in procs:
    result.addU32 cast[uint32](int32(p.codeOff - tableAt))
    result.addU32 uint32(p.codeLen)
    result.addU32 uint32(p.cfaOff)
    result.addU32 uint32(nameOff)
    nameOff += p.name.len + 1
  for p in procs:
    for ch in p.name: result.add byte(ch)
    result.add 0'u8
