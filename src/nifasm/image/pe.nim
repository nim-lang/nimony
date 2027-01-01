# PE (Portable Executable) binary format writer for Windows

import std / [streams, tables, syncio]

when not defined(windows):
  import std / os

import ../core/[buffers, relocs]

import dwarf   # the per-proc unwind FACTS (`ProcUnwind`); `.pdata`/`.xdata` below
               # is the third encoding of them, next to `.eh_frame` and Mach-O's

include compat2   # canRaise

type
  # Import info for dynamic linking (same as macho.nim)
  ImportedLibInfo* = object
    name*: string
    ordinal*: int

  ExternalProcInfo* = object
    name*: string         # Internal name
    extName*: string      # External symbol name (e.g. "ExitProcess")
    libOrdinal*: int      # Which library (1-based)
    gotSlot*: int         # IAT slot index
    callSites*: seq[int]  # Positions of CALL instructions

  DynLinkInfo* = object
    libs*: seq[ImportedLibInfo]
    extProcs*: seq[ExternalProcInfo]

  # DOS Header (64 bytes)
  IMAGE_DOS_HEADER* = object
    e_magic*: uint16      # Magic number ("MZ")
    e_cblp*: uint16       # Bytes on last page of file
    e_cp*: uint16         # Pages in file
    e_crlc*: uint16       # Relocations
    e_cparhdr*: uint16    # Size of header in paragraphs
    e_minalloc*: uint16   # Minimum extra paragraphs needed
    e_maxalloc*: uint16   # Maximum extra paragraphs needed
    e_ss*: uint16         # Initial (relative) SS value
    e_sp*: uint16         # Initial SP value
    e_csum*: uint16       # Checksum
    e_ip*: uint16         # Initial IP value
    e_cs*: uint16         # Initial (relative) CS value
    e_lfarlc*: uint16     # File address of relocation table
    e_ovno*: uint16       # Overlay number
    e_res*: array[4, uint16]   # Reserved words
    e_oemid*: uint16      # OEM identifier
    e_oeminfo*: uint16    # OEM information
    e_res2*: array[10, uint16] # Reserved words
    e_lfanew*: uint32     # File address of PE header

  # COFF File Header (20 bytes)
  IMAGE_FILE_HEADER* = object
    Machine*: uint16
    NumberOfSections*: uint16
    TimeDateStamp*: uint32
    PointerToSymbolTable*: uint32
    NumberOfSymbols*: uint32
    SizeOfOptionalHeader*: uint16
    Characteristics*: uint16

  # Data Directory entry (8 bytes)
  IMAGE_DATA_DIRECTORY* = object
    VirtualAddress*: uint32
    Size*: uint32

  # Optional Header for PE32+ (64-bit) - 112 bytes + data directories
  IMAGE_OPTIONAL_HEADER64* = object
    Magic*: uint16
    MajorLinkerVersion*: uint8
    MinorLinkerVersion*: uint8
    SizeOfCode*: uint32
    SizeOfInitializedData*: uint32
    SizeOfUninitializedData*: uint32
    AddressOfEntryPoint*: uint32
    BaseOfCode*: uint32
    ImageBase*: uint64
    SectionAlignment*: uint32
    FileAlignment*: uint32
    MajorOperatingSystemVersion*: uint16
    MinorOperatingSystemVersion*: uint16
    MajorImageVersion*: uint16
    MinorImageVersion*: uint16
    MajorSubsystemVersion*: uint16
    MinorSubsystemVersion*: uint16
    Win32VersionValue*: uint32
    SizeOfImage*: uint32
    SizeOfHeaders*: uint32
    CheckSum*: uint32
    Subsystem*: uint16
    DllCharacteristics*: uint16
    SizeOfStackReserve*: uint64
    SizeOfStackCommit*: uint64
    SizeOfHeapReserve*: uint64
    SizeOfHeapCommit*: uint64
    LoaderFlags*: uint32
    NumberOfRvaAndSizes*: uint32
    DataDirectory*: array[16, IMAGE_DATA_DIRECTORY]

  # Section Header (40 bytes)
  IMAGE_SECTION_HEADER* = object
    Name*: array[8, byte]
    VirtualSize*: uint32
    VirtualAddress*: uint32
    SizeOfRawData*: uint32
    PointerToRawData*: uint32
    PointerToRelocations*: uint32
    PointerToLinenumbers*: uint32
    NumberOfRelocations*: uint16
    NumberOfLinenumbers*: uint16
    Characteristics*: uint32

  # Import Directory Entry (20 bytes)
  IMAGE_IMPORT_DESCRIPTOR* = object
    OriginalFirstThunk*: uint32  # RVA to ILT (Import Lookup Table)
    TimeDateStamp*: uint32
    ForwarderChain*: uint32
    Name*: uint32                # RVA to DLL name
    FirstThunk*: uint32          # RVA to IAT (Import Address Table)

const
  # DOS Header magic
  IMAGE_DOS_SIGNATURE* = 0x5A4D'u16  # "MZ"

  # PE Signature
  IMAGE_NT_SIGNATURE* = 0x00004550'u32  # "PE\0\0"

  # Machine types
  IMAGE_FILE_MACHINE_AMD64* = 0x8664'u16
  IMAGE_FILE_MACHINE_ARM64* = 0xAA64'u16

  # File characteristics
  IMAGE_FILE_RELOCS_STRIPPED* = 0x0001'u16
  IMAGE_FILE_EXECUTABLE_IMAGE* = 0x0002'u16
  IMAGE_FILE_LARGE_ADDRESS_AWARE* = 0x0020'u16

  # Optional header magic
  IMAGE_NT_OPTIONAL_HDR64_MAGIC* = 0x20B'u16  # PE32+

  # Subsystem
  IMAGE_SUBSYSTEM_WINDOWS_CUI* = 3'u16  # Console application
  IMAGE_SUBSYSTEM_WINDOWS_GUI* = 2'u16  # GUI application
  IMAGE_SUBSYSTEM_EFI_APPLICATION* = 10'u16  # UEFI application (unloaded when it returns)

  # DLL characteristics
  IMAGE_DLLCHARACTERISTICS_HIGH_ENTROPY_VA* = 0x0020'u16
  IMAGE_DLLCHARACTERISTICS_DYNAMIC_BASE* = 0x0040'u16
  IMAGE_DLLCHARACTERISTICS_NX_COMPAT* = 0x0100'u16
  IMAGE_DLLCHARACTERISTICS_TERMINAL_SERVER_AWARE* = 0x8000'u16

  # Section characteristics
  IMAGE_SCN_CNT_CODE* = 0x00000020'u32
  IMAGE_SCN_CNT_INITIALIZED_DATA* = 0x00000040'u32
  IMAGE_SCN_CNT_UNINITIALIZED_DATA* = 0x00000080'u32
  IMAGE_SCN_MEM_DISCARDABLE* = 0x02000000'u32
  IMAGE_SCN_MEM_EXECUTE* = 0x20000000'u32
  IMAGE_SCN_MEM_READ* = 0x40000000'u32
  IMAGE_SCN_MEM_WRITE* = 0x80000000'u32

  # Data directory indices
  IMAGE_DIRECTORY_ENTRY_EXPORT* = 0
  IMAGE_DIRECTORY_ENTRY_IMPORT* = 1
  IMAGE_DIRECTORY_ENTRY_RESOURCE* = 2
  IMAGE_DIRECTORY_ENTRY_EXCEPTION* = 3
  IMAGE_DIRECTORY_ENTRY_SECURITY* = 4
  IMAGE_DIRECTORY_ENTRY_BASERELOC* = 5
  IMAGE_DIRECTORY_ENTRY_DEBUG* = 6
  IMAGE_DIRECTORY_ENTRY_ARCHITECTURE* = 7
  IMAGE_DIRECTORY_ENTRY_GLOBALPTR* = 8
  IMAGE_DIRECTORY_ENTRY_TLS* = 9
  IMAGE_DIRECTORY_ENTRY_LOAD_CONFIG* = 10
  IMAGE_DIRECTORY_ENTRY_BOUND_IMPORT* = 11
  IMAGE_DIRECTORY_ENTRY_IAT* = 12
  IMAGE_DIRECTORY_ENTRY_DELAY_IMPORT* = 13
  IMAGE_DIRECTORY_ENTRY_COM_DESCRIPTOR* = 14

  # Alignment
  FILE_ALIGNMENT* = 0x200'u32    # 512 bytes
  SECTION_ALIGNMENT* = 0x1000'u32  # 4KB

  # Default image base for executables
  DEFAULT_IMAGE_BASE* = 0x140000000'u64  # 64-bit default

  IMAGE_REL_BASED_ABSOLUTE* = 0'u16   ## padding entry; the loader skips it
  IMAGE_REL_BASED_DIR64* = 10'u16     ## add the load delta to a 64-bit field

type
  PeLayout* = object
    ## Where the sections landed, handed to `writePE`'s `patch` hook. The hook runs
    ## after layout and before anything is written, which is the only moment at which
    ## an address baked INTO the image can be computed.
    imageBase*: uint64
    textRva*, dataRva*: uint32
    iatRvas*: seq[uint32]  ## of the slot of each extern, by its `gotSlot`

  AbsSite* = object
    ## An 8-byte ABSOLUTE address baked into the image by the `patch` hook (a
    ## function-pointer global's initializer, a vtable slot). Unlike everything else
    ## nifasm emits — RIP-relative, hence load-address independent — these have to be
    ## fixed up if the loader rebases the image, so each one gets a base relocation.
    inData*: bool     ## the site is in `.data` rather than `.text`
    pos*: int         ## byte offset within that section

  PePatchProc* = proc (lay: PeLayout) {.closure.}

proc initDosHeader(peHeaderOffset: uint32): IMAGE_DOS_HEADER =
  result = default(IMAGE_DOS_HEADER)
  result.e_magic = IMAGE_DOS_SIGNATURE
  result.e_cblp = 0x90
  result.e_cp = 0x03
  result.e_cparhdr = 0x04
  result.e_maxalloc = 0xFFFF
  result.e_sp = 0xB8
  result.e_lfarlc = 0x40
  result.e_lfanew = peHeaderOffset

proc initFileHeader(machine: uint16; numSections: uint16; optHeaderSize: uint16): IMAGE_FILE_HEADER =
  result = default(IMAGE_FILE_HEADER)
  result.Machine = machine
  result.NumberOfSections = numSections
  result.TimeDateStamp = 0  # Can be set to current time
  result.PointerToSymbolTable = 0
  result.NumberOfSymbols = 0
  result.SizeOfOptionalHeader = optHeaderSize
  result.Characteristics = IMAGE_FILE_EXECUTABLE_IMAGE or IMAGE_FILE_LARGE_ADDRESS_AWARE

proc initOptionalHeader64(
  entryPoint: uint32;
  codeSize: uint32;
  imageBase: uint64;
  sizeOfImage: uint32;
  sizeOfHeaders: uint32;
  subsystem: uint16 = IMAGE_SUBSYSTEM_WINDOWS_CUI
): IMAGE_OPTIONAL_HEADER64 =
  result = default(IMAGE_OPTIONAL_HEADER64)
  result.Magic = IMAGE_NT_OPTIONAL_HDR64_MAGIC
  result.MajorLinkerVersion = 14
  result.MinorLinkerVersion = 0
  result.SizeOfCode = codeSize
  result.SizeOfInitializedData = 0
  result.SizeOfUninitializedData = 0
  result.AddressOfEntryPoint = entryPoint
  result.BaseOfCode = SECTION_ALIGNMENT
  result.ImageBase = imageBase
  result.SectionAlignment = SECTION_ALIGNMENT
  result.FileAlignment = FILE_ALIGNMENT
  result.MajorOperatingSystemVersion = 6
  result.MinorOperatingSystemVersion = 0
  result.MajorSubsystemVersion = 6
  result.MinorSubsystemVersion = 0
  result.SizeOfImage = sizeOfImage
  result.SizeOfHeaders = sizeOfHeaders
  result.Subsystem = subsystem
  result.DllCharacteristics = IMAGE_DLLCHARACTERISTICS_HIGH_ENTROPY_VA or
                              IMAGE_DLLCHARACTERISTICS_DYNAMIC_BASE or
                              IMAGE_DLLCHARACTERISTICS_NX_COMPAT or
                              IMAGE_DLLCHARACTERISTICS_TERMINAL_SERVER_AWARE
  # The stack is committed IN FULL, not grown on demand. Windows commits a
  # thread stack lazily: only `SizeOfStackCommit` is mapped, with a PAGE_GUARD
  # page below it, and the region grows one page at a time as that guard page is
  # touched. A prologue may only rely on that if it walks down its frame a page
  # at a time (MSVC's `__chkstk`, gcc's `-fstack-clash-protection`) — arkham's
  # `emitFrameSub` lowers rsp by the whole `(ssize)` in ONE `sub`, so any frame
  # bigger than a page lands PAST the guard page, on reserved-but-uncommitted
  # memory, and the first slot write takes an access violation. That is not
  # hypothetical: nimsem's own frames reach 24KB (six pages), which is what made
  # a native Windows boot die in stage 2 while linux/amd64 stayed green — Linux
  # grows the main thread's stack on any fault within the guard gap, so the same
  # single `sub` needs no probe there.
  #
  # Committing the whole reserve removes the guard-page protocol from the
  # picture entirely. It costs commit charge (pagefile accounting), not resident
  # memory — untouched pages are never backed. Emitting probes in `emitFrameSub`
  # would be the narrower fix, but the frame size is not known until nifasm's
  # `finalize` patches the `(ssize)` imm32, i.e. after the prologue bytes are
  # already emitted.
  result.SizeOfStackReserve = 0x800000  # 8MB, matching the usual Linux default
  result.SizeOfStackCommit = 0x800000   # == reserve: no lazy growth, no probes
  result.SizeOfHeapReserve = 0x100000   # 1MB
  result.SizeOfHeapCommit = 0x1000      # 4KB
  result.NumberOfRvaAndSizes = 16

proc initSectionHeader(
  name: string;
  virtualSize: uint32;
  virtualAddress: uint32;
  rawSize: uint32;
  rawAddress: uint32;
  characteristics: uint32
): IMAGE_SECTION_HEADER =
  result = default(IMAGE_SECTION_HEADER)
  for i in 0..<min(8, name.len):
    result.Name[i] = byte(name[i])
  result.VirtualSize = virtualSize
  result.VirtualAddress = virtualAddress
  result.SizeOfRawData = rawSize
  result.PointerToRawData = rawAddress
  result.Characteristics = characteristics

proc alignTo(value, alignment: uint32): uint32 =
  (value + alignment - 1) and not (alignment - 1)

# ── x64 exception data: `.pdata` (function table) + `.xdata` (unwind info) ───
#
# Windows does not read DWARF. Its unwinder walks a SORTED array of
# `RUNTIME_FUNCTION{begin, end, unwindInfo}` RVAs found through the PE's
# exception directory, and each `UNWIND_INFO` describes the prologue as a list
# of operations in REVERSE order — "to undo this frame from a PC inside it,
# apply the ops whose offset is ≤ the PC". That is the same fact `.eh_frame`
# states as a CFA program; only the encoding differs, which is why both come
# from one `ProcUnwind`.
#
# It is not optional on Win64: the ABI has no frame pointer either, so without
# `.pdata` the OS cannot unwind at all — no backtrace, and (once the runtime
# grows them) no SEH.

const
  UWOP_PUSH_NONVOL = 0'u8
  UWOP_ALLOC_LARGE = 1'u8
  UWOP_ALLOC_SMALL = 2'u8

proc unwindInfoFor*(p: ProcUnwind): seq[byte] =
  ## One `UNWIND_INFO` for `p`, or an empty seq when the proc is a LEAF — no
  ## pushes, no frame — which needs no entry at all: the OS then assumes the
  ## return address is at `[rsp]`, which for such a proc is exactly true.
  if p.steps.len == 0: return @[]
  var codes: seq[byte] = @[]                  # 2 bytes per slot
  var count = 0
  # Descending offset order is required: the unwinder replays the prologue
  # backwards, stopping at the first op that has not executed yet.
  for i in countdown(p.steps.len - 1, 0):
    let s = p.steps[i]
    let off = s.at - p.start
    if off > 0xFF:
      # Loud rather than silent: an omitted record does not mean "unknown", it
      # means "LEAF" to the OS unwinder, which would then read the return address
      # from the wrong slot. arkham's prologue is a handful of pushes and one
      # `sub`, so reaching this is a shape change, not a size.
      quit "nifasm: unwind info: prologue of " & p.name & " exceeds 255 bytes"
    let prev = (if i > 0: p.steps[i-1].cfaOff else: 8'i32)   # entry: the pushed RA
    let delta = s.cfaOff - prev
    if s.saves.len == 0 and delta == 0:
      # A frame whose only slots are zero-sized (a by-value `array[0, T]`
      # parameter) still opens with `sub rsp, 0`: a step that moves nothing,
      # so there is nothing for the unwinder to undo.
      discard
    elif s.saves.len == 1 and delta == 8:
      codes.add byte(off)
      codes.add byte(UWOP_PUSH_NONVOL or (uint8(s.saves[0].reg) shl 4))
      inc count
    elif s.saves.len == 0 and delta > 0 and (delta and 7) == 0:
      if delta <= 128:
        codes.add byte(off)
        codes.add byte(UWOP_ALLOC_SMALL or (uint8((delta div 8) - 1) shl 4))
        inc count
      elif delta < 512 * 1024:
        codes.add byte(off)
        codes.add byte(UWOP_ALLOC_LARGE or (0'u8 shl 4))
        let slots = uint16(delta div 8)
        codes.add byte(slots and 0xFF); codes.add byte((slots shr 8) and 0xFF)
        count += 2
      else:
        codes.add byte(off)
        codes.add byte(UWOP_ALLOC_LARGE or (1'u8 shl 4))
        let v = uint32(delta)
        codes.add byte(v and 0xFF); codes.add byte((v shr 8) and 0xFF)
        codes.add byte((v shr 16) and 0xFF); codes.add byte((v shr 24) and 0xFF)
        count += 3
    else:
      quit "nifasm: unwind info: unmodelled prologue step in " & p.name &
           " (cfa delta " & $delta & ", " & $s.saves.len & " saves)"
  # Every step moved nothing: the return address is still at `[rsp]`, which is
  # what the OS assumes of a proc without an entry.
  if count == 0: return @[]
  result = @[]
  result.add 1'u8                             # version 1, no flags
  result.add byte(p.steps[^1].at - p.start)   # SizeOfProlog
  result.add byte(count)                      # CountOfCodes
  result.add 0'u8                             # no frame register
  for b in codes: result.add b
  if (count and 1) != 0:                      # the code array is DWORD-aligned
    result.add 0'u8; result.add 0'u8

proc writePE*(code: var Buffer; dataImage: var seq[byte]; bssSize: int;
              entryOffset: uint32; machine: uint16; outfile: string;
              dynlink: DynLinkInfo = DynLinkInfo();
              absSites: seq[AbsSite] = @[];
              patch: PePatchProc = nil;
              unwind: seq[ProcUnwind] = @[];
              tlsTemplate: seq[byte] = @[];
              tlsIndexDataOff: int = -1;
              subsystem = IMAGE_SUBSYSTEM_WINDOWS_CUI;
              isFixed = false): PeLayout {.canRaise.} =
  ## Write a PE executable file. Returns where everything is.
  ##
  ## `isFixed`: the image is at its preferred base or does not start at all. What
  ## `nifexec` runs has to be, as later code is linked against its addresses.
  ##
  ## `dataImage` is the writable data section's initial contents (`bssSize` bytes; a
  ## shorter seq is zero-extended). `patch`, if given, runs once the section RVAs are
  ## known and before anything is written — that is where the caller bakes addresses
  ## into `code`/`dataImage` (globals' RIP-relative `lea` displacements, absolute
  ## function pointers). `absSites` lists the absolute 8-byte fields it writes, so
  ## they can be listed in `.reloc` and survive ASLR.
  ##
  ## `tlsTemplate`, when non-empty, is one thread's thread-local block as it starts
  ## out; it gets a `.tls` section and an `IMAGE_TLS_DIRECTORY64`, and the loader
  ## then copies it for every thread the process creates — `CreateThread`'d ones
  ## included — recording the copy's address in
  ## `TEB->ThreadLocalStoragePointer[*AddressOfIndex]`. `tlsIndexDataOff` is the
  ## byte offset in `dataImage` of the 8-byte cell that index is written into.
  let hasExtProcs = dynlink.extProcs.len > 0
  let dataSize = uint32(bssSize)
  let hasData = dataSize > 0

  # DOS header size
  let dosHeaderSize = sizeof(IMAGE_DOS_HEADER).uint32
  # DOS stub - minimal stub that just exits (required for some PE loaders)
  # The stub goes from offset 64 to 127, PE signature at 128 (0x80)
  const dosStub: array[64, byte] = [
    # Simple DOS stub: push cs; pop ds; mov dx, msg; mov ah, 9; int 21h; mov ax, 4c01h; int 21h
    0x0E'u8, 0x1F, 0xBA, 0x0E, 0x00, 0xB4, 0x09, 0xCD,
    0x21, 0xB8, 0x01, 0x4C, 0xCD, 0x21, 0x54, 0x68,
    0x69, 0x73, 0x20, 0x70, 0x72, 0x6F, 0x67, 0x72,  # "This progr"
    0x61, 0x6D, 0x20, 0x63, 0x61, 0x6E, 0x6E, 0x6F,  # "am canno"
    0x74, 0x20, 0x62, 0x65, 0x20, 0x72, 0x75, 0x6E,  # "t be run"
    0x20, 0x69, 0x6E, 0x20, 0x44, 0x4F, 0x53, 0x20,  # " in DOS "
    0x6D, 0x6F, 0x64, 0x65, 0x2E, 0x0D, 0x0D, 0x0A,  # "mode.\r\r\n"
    0x24, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,  # "$" + padding
  ]
  let dosStubSize = uint32(dosStub.len)
  # PE signature at offset 128 (0x80) - standard location
  let peSignatureOffset = dosHeaderSize + dosStubSize
  let peSignatureSize = 4'u32

  # Headers after PE signature
  let fileHeaderSize = sizeof(IMAGE_FILE_HEADER).uint32
  let optHeaderSize = sizeof(IMAGE_OPTIONAL_HEADER64).uint32

  # Calculate number of sections. Every `inc` here MUST have a matching section
  # header written below — a count that overshoots makes the loader read the padding
  # after the real headers as one more section descriptor.
  # `.tls` sits BEFORE `.reloc` on purpose: the four absolute VAs in its directory
  # need relocation entries, so its RVA has to be settled before the reloc table is
  # built. Placed after `.reloc` the two would define each other.
  let hasTls = tlsTemplate.len > 0 and tlsIndexDataOff >= 0
  var numSections = 1'u16  # .text
  if hasExtProcs:
    inc numSections  # .idata for imports
  if hasData:
    inc numSections  # .data: globals (zero-filled unless statically initialized)
  if hasTls:
    inc numSections  # .tls: one thread's block template, plus its directory
  inc numSections  # .reloc for ASLR support
  # `.pdata`: the x64 function table plus the `UNWIND_INFO` blobs it points at.
  # One section for both — the exception directory addresses the table by RVA and
  # each record addresses its own blob the same way, so nothing requires them to
  # be apart. Collected here because it decides the section COUNT; the bytes are
  # filled in once the RVAs are known.
  var pdataFns: seq[(int, int, seq[byte])] = @[]     # (begin, end, unwind info)
  # x86-64 only: ARM64 Windows encodes its unwind data with a different opcode
  # set entirely, so emitting these there would be worse than emitting nothing.
  if machine == IMAGE_FILE_MACHINE_AMD64:
    for p in unwind:
      if p.stop <= p.start: continue
      let ui = unwindInfoFor(p)
      if ui.len > 0: pdataFns.add (p.start, p.stop, ui)
  let hasPdata = pdataFns.len > 0
  if hasPdata: inc numSections

  let sectionHeadersSize = uint32(numSections) * sizeof(IMAGE_SECTION_HEADER).uint32

  # Total headers size (aligned to file alignment)
  let headersSize = alignTo(
    peSignatureOffset + peSignatureSize + fileHeaderSize + optHeaderSize + sectionHeadersSize,
    FILE_ALIGNMENT
  )

  # .text section
  let textRva = SECTION_ALIGNMENT
  let textSize = uint32(code.data.len)
  let textRawSize = alignTo(textSize, FILE_ALIGNMENT)
  let textFileOffset = headersSize

  # Build import data if needed
  var idataBytes: seq[byte] = @[]
  var iatRva = 0'u32
  var iatSize = 0'u32
  var idataRva = 0'u32
  var idataSize = 0'u32

  if hasExtProcs:
    # Build import directory and tables
    # Structure:
    # - Import Directory Table (array of IMAGE_IMPORT_DESCRIPTOR, null-terminated)
    # - Import Lookup Table (ILT) - one per DLL
    # - Import Address Table (IAT) - one per DLL
    # - Hint/Name Table
    # - DLL names

    let numDlls = dynlink.libs.len
    let importDescSize = sizeof(IMAGE_IMPORT_DESCRIPTOR)

    # Calculate sizes
    var hintNameTableSize = 0
    for ext in dynlink.extProcs:
      hintNameTableSize += 2 + ext.extName.len + 1  # hint(2) + name + null
      if (hintNameTableSize mod 2) != 0:
        inc hintNameTableSize  # Padding

    var dllNamesSize = 0
    for lib in dynlink.libs:
      dllNamesSize += lib.name.len + 1

    let iltSize = (dynlink.extProcs.len + numDlls) * 8  # 8 bytes per entry + null terminators
    iatSize = uint32(iltSize)

    # Layout within .idata:
    # Offset 0: Import Directory Table
    # Offset X: ILT entries
    # Offset Y: IAT entries
    # Offset Z: Hint/Name Table
    # Offset W: DLL names

    let idtOffset = 0
    let idtSize = (numDlls + 1) * importDescSize  # +1 for null terminator
    let iltOffset = idtSize
    let iatOffset = iltOffset + iltSize
    let hintOffset = iatOffset + iltSize
    let dllNamesOffset = hintOffset + hintNameTableSize

    idataSize = uint32(dllNamesOffset + dllNamesSize)
    idataBytes = newSeq[byte](alignTo(idataSize, FILE_ALIGNMENT).int)

    # .idata section comes after .text
    idataRva = alignTo(textRva + textSize, SECTION_ALIGNMENT)
    iatRva = idataRva + uint32(iatOffset)

    # Build import directory entries
    var currentHintOffset = hintOffset
    var currentDllNameOffset = dllNamesOffset
    var currentIltOffset = iltOffset
    var currentIatOffset = iatOffset

    for libIdx, lib in dynlink.libs:
      # Write DLL name
      for c in lib.name:
        idataBytes[currentDllNameOffset] = byte(c)
        inc currentDllNameOffset
      idataBytes[currentDllNameOffset] = 0
      inc currentDllNameOffset

      # Import Directory entry
      let descOffset = idtOffset + libIdx * importDescSize
      let iltRva = idataRva + uint32(currentIltOffset)
      let iatRvaEntry = idataRva + uint32(currentIatOffset)
      let dllNameRva = idataRva + uint32(currentDllNameOffset - lib.name.len - 1)

      # Write descriptor fields (little-endian)
      # OriginalFirstThunk (ILT RVA)
      idataBytes[descOffset + 0] = byte(iltRva and 0xFF)
      idataBytes[descOffset + 1] = byte((iltRva shr 8) and 0xFF)
      idataBytes[descOffset + 2] = byte((iltRva shr 16) and 0xFF)
      idataBytes[descOffset + 3] = byte((iltRva shr 24) and 0xFF)
      # TimeDateStamp
      idataBytes[descOffset + 4] = 0
      idataBytes[descOffset + 5] = 0
      idataBytes[descOffset + 6] = 0
      idataBytes[descOffset + 7] = 0
      # ForwarderChain
      idataBytes[descOffset + 8] = 0xFF
      idataBytes[descOffset + 9] = 0xFF
      idataBytes[descOffset + 10] = 0xFF
      idataBytes[descOffset + 11] = 0xFF
      # Name RVA
      idataBytes[descOffset + 12] = byte(dllNameRva and 0xFF)
      idataBytes[descOffset + 13] = byte((dllNameRva shr 8) and 0xFF)
      idataBytes[descOffset + 14] = byte((dllNameRva shr 16) and 0xFF)
      idataBytes[descOffset + 15] = byte((dllNameRva shr 24) and 0xFF)
      # FirstThunk (IAT RVA)
      idataBytes[descOffset + 16] = byte(iatRvaEntry and 0xFF)
      idataBytes[descOffset + 17] = byte((iatRvaEntry shr 8) and 0xFF)
      idataBytes[descOffset + 18] = byte((iatRvaEntry shr 16) and 0xFF)
      idataBytes[descOffset + 19] = byte((iatRvaEntry shr 24) and 0xFF)

      # Write ILT and IAT entries for this DLL's imports
      for ext in dynlink.extProcs:
        if ext.libOrdinal == lib.ordinal:
          let hintNameRva = idataRva + uint32(currentHintOffset)

          # Write hint/name entry
          idataBytes[currentHintOffset] = 0  # Hint (low byte)
          idataBytes[currentHintOffset + 1] = 0  # Hint (high byte)
          for i, c in ext.extName:
            idataBytes[currentHintOffset + 2 + i] = byte(c)
          idataBytes[currentHintOffset + 2 + ext.extName.len] = 0
          currentHintOffset += 2 + ext.extName.len + 1
          if (currentHintOffset mod 2) != 0:
            inc currentHintOffset

          # Write ILT entry (8 bytes, RVA to hint/name)
          idataBytes[currentIltOffset + 0] = byte(hintNameRva and 0xFF)
          idataBytes[currentIltOffset + 1] = byte((hintNameRva shr 8) and 0xFF)
          idataBytes[currentIltOffset + 2] = byte((hintNameRva shr 16) and 0xFF)
          idataBytes[currentIltOffset + 3] = byte((hintNameRva shr 24) and 0xFF)
          idataBytes[currentIltOffset + 4] = 0
          idataBytes[currentIltOffset + 5] = 0
          idataBytes[currentIltOffset + 6] = 0
          idataBytes[currentIltOffset + 7] = 0
          currentIltOffset += 8

          # Write IAT entry (same as ILT, will be overwritten by loader)
          idataBytes[currentIatOffset + 0] = byte(hintNameRva and 0xFF)
          idataBytes[currentIatOffset + 1] = byte((hintNameRva shr 8) and 0xFF)
          idataBytes[currentIatOffset + 2] = byte((hintNameRva shr 16) and 0xFF)
          idataBytes[currentIatOffset + 3] = byte((hintNameRva shr 24) and 0xFF)
          idataBytes[currentIatOffset + 4] = 0
          idataBytes[currentIatOffset + 5] = 0
          idataBytes[currentIatOffset + 6] = 0
          idataBytes[currentIatOffset + 7] = 0
          currentIatOffset += 8

      # Null terminator for this DLL's ILT and IAT
      currentIltOffset += 8
      currentIatOffset += 8

  # .data section (globals) comes after .idata — or straight after .text when there
  # are no imports.
  var dataRva = 0'u32
  if hasData:
    dataRva = if hasExtProcs: alignTo(idataRva + idataSize, SECTION_ALIGNMENT)
              else: alignTo(textRva + textSize, SECTION_ALIGNMENT)
    if dataImage.len < bssSize: dataImage.setLen bssSize      # the rest is zero-filled
    elif dataImage.len > bssSize: dataImage.setLen bssSize

  # `.tls`, whose RVA the reloc table below needs. The section holds the DIRECTORY
  # first (the loader reads it there), then the one-entry NULL callback array it
  # has to name, then the template the loader copies per thread:
  #     0x00  IMAGE_TLS_DIRECTORY64            (40 bytes)
  #     0x28  a single NULL callback pointer   (8 bytes)
  #     0x40  the template                     (`tlsTemplate.len` bytes)
  const TlsDirSize = 40'u32
  const TlsCallbacksOff = 40'u32
  const TlsTemplateOff = 64'u32
  var tlsRva = 0'u32
  var tlsSize = 0'u32
  if hasTls:
    tlsRva = if hasData: alignTo(dataRva + dataSize, SECTION_ALIGNMENT)
             elif hasExtProcs: alignTo(idataRva + idataSize, SECTION_ALIGNMENT)
             else: alignTo(textRva + textSize, SECTION_ALIGNMENT)
    tlsSize = TlsTemplateOff + uint32(tlsTemplate.len)

  # The layout is settled: let the caller bake its addresses in before anything is
  # written. Everything else nifasm emits is RIP-relative and needed no layout.
  result = PeLayout(imageBase: DEFAULT_IMAGE_BASE, textRva: textRva, dataRva: dataRva)
  if patch != nil: patch(result)

  # Build the .reloc section. Windows requires a valid one whenever DYNAMIC_BASE is
  # set — and it must genuinely list every ABSOLUTE field the image contains, or a
  # rebased load leaves those pointers aimed at the preferred base. `absSites` are the
  # 8-byte pointers the `patch` hook wrote; everything else is RIP-relative and needs
  # no entry. Entries are grouped into per-4K-page blocks, each `(type shl 12) or
  # offset-in-page`, and every block is padded to a 4-byte multiple.
  var relocBytes: seq[byte] = @[]
  block:
    var byPage = initOrderedTable[uint32, seq[uint16]]()
    template noteAbs(rva: uint32) =
      let page = rva and not (SECTION_ALIGNMENT - 1)
      byPage.mgetOrPut(page, @[]).add uint16((IMAGE_REL_BASED_DIR64 shl 12) or
                                             uint16(rva - page))
    for s in absSites:
      noteAbs((if s.inData: dataRva else: textRva) + uint32(s.pos))
    if hasTls:
      # The directory's first four fields are absolute VAs, not RVAs — the one
      # place in a PE where that is so, and the reason `.tls` needs entries here
      # at all. Start/End of the template, the index cell, the callback array.
      for i in 0'u32 ..< 4'u32: noteAbs(tlsRva + i * 8)
    if byPage.len == 0:
      # No absolute fields at all — emit the one empty block the loader tolerates,
      # so the directory is still valid.
      byPage[textRva] = @[]
    for page, entries in byPage:
      var es = entries
      if (es.len and 1) != 0: es.add uint16(IMAGE_REL_BASED_ABSOLUTE shl 12)  # pad to 4 bytes
      if es.len == 0: es.add(uint16(0)); es.add(uint16(0))
      let blockSize = uint32(8 + es.len * 2)
      for i in 0 ..< 4: relocBytes.add byte((page shr (8 * i)) and 0xFF)
      for i in 0 ..< 4: relocBytes.add byte((blockSize shr (8 * i)) and 0xFF)
      for e in es:
        relocBytes.add byte(e and 0xFF)
        relocBytes.add byte((e shr 8) and 0xFF)

  let relocSize = uint32(relocBytes.len)
  let relocRawSize = alignTo(relocSize, FILE_ALIGNMENT)

  # Calculate final image size
  var sizeOfImage = textRva + alignTo(textSize, SECTION_ALIGNMENT)
  if hasExtProcs:
    sizeOfImage = idataRva + alignTo(idataSize, SECTION_ALIGNMENT)
  if hasData:
    sizeOfImage = dataRva + alignTo(dataSize, SECTION_ALIGNMENT)
  if hasTls:
    sizeOfImage = tlsRva + alignTo(tlsSize, SECTION_ALIGNMENT)
  # Add .reloc section to image size
  let relocRva = sizeOfImage
  sizeOfImage = relocRva + alignTo(relocSize, SECTION_ALIGNMENT)

  # `.pdata` last: now that `textRva` and its own RVA are known, the three RVAs of
  # each `RUNTIME_FUNCTION` can be baked in. The array must be SORTED by start
  # address — the OS binary-searches it — which it is, because procs are recorded
  # in emission order and that is address order.
  let pdataRva = sizeOfImage
  var pdataBytes: seq[byte] = @[]
  if hasPdata:
    let tableSize = pdataFns.len * 12
    var blobs: seq[byte] = @[]
    var blobOff: seq[int] = @[]
    for it in pdataFns:
      while (blobs.len and 3) != 0: blobs.add 0'u8   # UNWIND_INFO is DWORD-aligned
      blobOff.add tableSize + blobs.len
      for b in it[2]: blobs.add b
    template addRva(v: uint32) =
      for i in 0 ..< 4: pdataBytes.add byte((v shr (8 * i)) and 0xFF)
    for i in 0 ..< pdataFns.len:
      addRva(textRva + uint32(pdataFns[i][0]))
      addRva(textRva + uint32(pdataFns[i][1]))
      addRva(pdataRva + uint32(blobOff[i]))
    for b in blobs: pdataBytes.add b
    sizeOfImage = pdataRva + alignTo(uint32(pdataBytes.len), SECTION_ALIGNMENT)

  # Create headers
  var dosHeader = initDosHeader(peSignatureOffset)
  var fileHeader = initFileHeader(machine, numSections, uint16(optHeaderSize))
  var optHeader = initOptionalHeader64(
    textRva + entryOffset,
    textRawSize,
    DEFAULT_IMAGE_BASE,
    sizeOfImage,
    headersSize,
    subsystem
  )
  if isFixed:
    fileHeader.Characteristics = fileHeader.Characteristics or IMAGE_FILE_RELOCS_STRIPPED
    optHeader.DllCharacteristics = optHeader.DllCharacteristics and
      not (IMAGE_DLLCHARACTERISTICS_HIGH_ENTROPY_VA or IMAGE_DLLCHARACTERISTICS_DYNAMIC_BASE)

  # Set import directory in data directory
  if hasExtProcs:
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_IMPORT].VirtualAddress = idataRva
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_IMPORT].Size = idataSize
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_IAT].VirtualAddress = iatRva
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_IAT].Size = iatSize

  if hasTls:
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_TLS].VirtualAddress = tlsRva
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_TLS].Size = TlsDirSize

  # Set base relocation directory
  if not isFixed:
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_BASERELOC].VirtualAddress = relocRva
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_BASERELOC].Size = relocSize

  # The exception directory addresses the FUNCTION TABLE only — its size is the
  # table's, not the section's, since the `UNWIND_INFO` blobs share the section
  # but are reached through each record's third RVA.
  if hasPdata:
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_EXCEPTION].VirtualAddress = pdataRva
    optHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_EXCEPTION].Size = uint32(pdataFns.len * 12)

  # Create section headers
  var textSection = initSectionHeader(
    ".text",
    textSize,
    textRva,
    textRawSize,
    textFileOffset,
    IMAGE_SCN_CNT_CODE or IMAGE_SCN_MEM_EXECUTE or IMAGE_SCN_MEM_READ
  )

  var idataSection = default(IMAGE_SECTION_HEADER)
  var idataFileOffset = 0'u32
  var idataRawSize = 0'u32
  if hasExtProcs:
    idataFileOffset = textFileOffset + textRawSize
    idataRawSize = alignTo(idataSize, FILE_ALIGNMENT)
    idataSection = initSectionHeader(
      ".idata",
      idataSize,
      idataRva,
      idataRawSize,
      idataFileOffset,
      IMAGE_SCN_CNT_INITIALIZED_DATA or IMAGE_SCN_MEM_READ or IMAGE_SCN_MEM_WRITE
    )

  # .data section (globals) — after .idata, or straight after .text
  var dataSection = default(IMAGE_SECTION_HEADER)
  var dataFileOffset = 0'u32
  var dataRawSize = 0'u32
  if hasData:
    dataFileOffset = if hasExtProcs: idataFileOffset + idataRawSize
                     else: textFileOffset + textRawSize
    # Only the INITIALIZED prefix goes into the file: a section whose
    # `SizeOfRawData` is below its `VirtualSize` is zero-filled by the loader
    # (Windows and UEFI alike), and the zero tail is where `.bss` lives — a
    # bare-metal image's heap among it, which would otherwise be megabytes of
    # zeros on disk. `patch` has run, so every address it baked is in the prefix.
    var initLen = dataImage.len
    while initLen > 0 and dataImage[initLen-1] == 0: dec initLen
    dataRawSize = alignTo(uint32(initLen), FILE_ALIGNMENT)
    dataSection = initSectionHeader(
      ".data",
      dataSize,
      dataRva,
      dataRawSize,
      dataFileOffset,
      IMAGE_SCN_CNT_INITIALIZED_DATA or IMAGE_SCN_MEM_READ or IMAGE_SCN_MEM_WRITE
    )

  # .tls section: the directory, the NULL callback array, then the template.
  var tlsSection = default(IMAGE_SECTION_HEADER)
  var tlsFileOffset = 0'u32
  var tlsRawSize = 0'u32
  var tlsBytes: seq[byte] = @[]
  if hasTls:
    tlsFileOffset = if hasData: dataFileOffset + dataRawSize
                    elif hasExtProcs: idataFileOffset + idataRawSize
                    else: textFileOffset + textRawSize
    tlsBytes = newSeq[byte](int(tlsSize))
    let base = DEFAULT_IMAGE_BASE
    template putQ(at: uint32; v: uint64) =
      for i in 0 ..< 8: tlsBytes[int(at) + i] = byte((v shr (8 * i)) and 0xFF)
    # StartAddressOfRawData / EndAddressOfRawData delimit the template; the loader
    # copies exactly those bytes and then zero-fills `SizeOfZeroFill` more (we bake
    # every initializer into the template instead, so that stays 0).
    putQ(0, base + uint64(tlsRva + TlsTemplateOff))
    putQ(8, base + uint64(tlsRva + TlsTemplateOff) + uint64(tlsTemplate.len))
    # AddressOfIndex: the cell in `.data` the loader writes this image's TLS slot
    # number into — the index arkham uses against `gs:[0x58]`.
    putQ(16, base + uint64(dataRva) + uint64(tlsIndexDataOff))
    # AddressOfCallBacks must name a NULL-terminated array even when there are no
    # callbacks, so it points at the eight zero bytes reserved above.
    putQ(24, base + uint64(tlsRva + TlsCallbacksOff))
    # SizeOfZeroFill (at 32) and Characteristics (at 36) both stay 0.
    for i in 0 ..< tlsTemplate.len:
      tlsBytes[int(TlsTemplateOff) + i] = tlsTemplate[i]
    tlsRawSize = alignTo(tlsSize, FILE_ALIGNMENT)
    tlsSection = initSectionHeader(
      ".tls",
      tlsSize,
      tlsRva,
      tlsRawSize,
      tlsFileOffset,
      IMAGE_SCN_CNT_INITIALIZED_DATA or IMAGE_SCN_MEM_READ or IMAGE_SCN_MEM_WRITE
    )

  # .reloc section (comes after .tls / .data / .idata / .text)
  var relocFileOffset = textFileOffset + textRawSize
  if hasExtProcs:
    relocFileOffset = idataFileOffset + idataRawSize
  if hasData:
    relocFileOffset = dataFileOffset + dataRawSize
  if hasTls:
    relocFileOffset = tlsFileOffset + tlsRawSize
  var relocSection = initSectionHeader(
    ".reloc",
    relocSize,
    relocRva,
    relocRawSize,
    relocFileOffset,
    IMAGE_SCN_CNT_INITIALIZED_DATA or IMAGE_SCN_MEM_READ or IMAGE_SCN_MEM_DISCARDABLE
  )

  var pdataSection = default(IMAGE_SECTION_HEADER)
  var pdataFileOffset = 0'u32
  var pdataRawSize = 0'u32
  if hasPdata:
    pdataFileOffset = relocFileOffset + relocRawSize
    pdataRawSize = alignTo(uint32(pdataBytes.len), FILE_ALIGNMENT)
    pdataSection = initSectionHeader(
      ".pdata",
      uint32(pdataBytes.len),
      pdataRva,
      pdataRawSize,
      pdataFileOffset,
      IMAGE_SCN_CNT_INITIALIZED_DATA or IMAGE_SCN_MEM_READ
    )

  # Write file
  var f = newFileStream(outfile, fmWrite)
  if f == nil:
    quit("nifasm: Failed to create file: " & outfile)

  # DOS Header (use writeData for explicit binary write)
  f.writeData(unsafeAddr dosHeader, sizeof(dosHeader))

  # DOS Stub
  f.writeData(unsafeAddr dosStub[0], dosStub.len)

  # PE Signature
  var peSignature = IMAGE_NT_SIGNATURE
  f.writeData(unsafeAddr peSignature, sizeof(peSignature))

  # File Header
  f.writeData(unsafeAddr fileHeader, sizeof(fileHeader))

  # Optional Header
  f.writeData(unsafeAddr optHeader, sizeof(optHeader))

  # Section Headers — one per `numSections` above, in the same order as the section
  # bodies written below.
  f.writeData(unsafeAddr textSection, sizeof(textSection))
  if hasExtProcs:
    f.writeData(unsafeAddr idataSection, sizeof(idataSection))
  if hasData:
    f.writeData(unsafeAddr dataSection, sizeof(dataSection))
  if hasTls:
    f.writeData(unsafeAddr tlsSection, sizeof(tlsSection))
  f.writeData(unsafeAddr relocSection, sizeof(relocSection))
  if hasPdata:
    f.writeData(unsafeAddr pdataSection, sizeof(pdataSection))

  # Padding to first section
  let currentPos = peSignatureOffset + peSignatureSize + fileHeaderSize + optHeaderSize + sectionHeadersSize
  let paddingToText = int(headersSize - currentPos)
  if paddingToText > 0:
    var zeros = newSeq[byte](paddingToText)
    f.writeData(unsafeAddr zeros[0], paddingToText)

  # Patch IAT call relocations to point to IAT entries
  if hasExtProcs:
    # Create a mapping from IAT slot index to IAT entry RVA
    var slotToRva: seq[uint32] = @[]
    var iatSlotIndex = 0
    for lib in dynlink.libs:
      for ext in dynlink.extProcs:
        if ext.libOrdinal == lib.ordinal:
          let iatEntryRva = iatRva + uint32(iatSlotIndex * 8)
          # Ensure slotToRva is large enough
          while slotToRva.len <= ext.gotSlot:
            slotToRva.add(0'u32)
          slotToRva[ext.gotSlot] = iatEntryRva
          inc iatSlotIndex
      # Account for null terminator after each library's IAT entries
      inc iatSlotIndex
    result.iatRvas = slotToRva

    # Patch IAT call relocations
    for reloc in code.relocs:
      if reloc.kind == rkIatCall:
        let iatSlot = int(reloc.target)
        if iatSlot < slotToRva.len:
          let iatEntryRva = slotToRva[iatSlot]
          # For RIP-relative addressing: disp = (IAT_RVA) - (call_inst_end_RVA)
          let callInstEndRva = textRva + uint32(reloc.position + 6)
          let disp32 = int32(iatEntryRva) - int32(callInstEndRva)

          # Patch the displacement directly in the code buffer
          code.data[reloc.position + 2] = byte(disp32 and 0xFF)
          code.data[reloc.position + 3] = byte((disp32 shr 8) and 0xFF)
          code.data[reloc.position + 4] = byte((disp32 shr 16) and 0xFF)
          code.data[reloc.position + 5] = byte((disp32 shr 24) and 0xFF)

  # .text section
  if code.data.len > 0:
    f.writeData(code.data.rawData, code.data.len)
    let textPadding = int(textRawSize) - code.data.len
    if textPadding > 0:
      var zeros = newSeq[byte](textPadding)
      f.writeData(unsafeAddr zeros[0], textPadding)

  # .idata section
  if hasExtProcs and idataBytes.len > 0:
    f.writeData(unsafeAddr idataBytes[0], idataBytes.len)
    # Padding for .idata
    let idataPadding = int(idataRawSize) - idataBytes.len
    if idataPadding > 0:
      var zeros = newSeq[byte](idataPadding)
      f.writeData(unsafeAddr zeros[0], idataPadding)

  # .data section
  if hasData:
    let dataWritten = min(dataImage.len, int(dataRawSize))
    if dataWritten > 0:
      f.writeData(unsafeAddr dataImage[0], dataWritten)
    let dataPadding = int(dataRawSize) - dataWritten
    if dataPadding > 0:
      var zeros = newSeq[byte](dataPadding)
      f.writeData(unsafeAddr zeros[0], dataPadding)

  # .tls section: directory, NULL callback array, template
  if hasTls:
    f.writeData(unsafeAddr tlsBytes[0], tlsBytes.len)
    let tlsPadding = int(tlsRawSize) - tlsBytes.len
    if tlsPadding > 0:
      var zeros = newSeq[byte](tlsPadding)
      f.writeData(unsafeAddr zeros[0], tlsPadding)

  # .reloc section
  f.writeData(unsafeAddr relocBytes[0], relocBytes.len)
  # Padding for .reloc
  let relocPadding = int(relocRawSize) - relocBytes.len
  if relocPadding > 0:
    var zeros = newSeq[byte](relocPadding)
    f.writeData(unsafeAddr zeros[0], relocPadding)

  # .pdata section: the function table, then the `UNWIND_INFO` blobs
  if hasPdata:
    f.writeData(unsafeAddr pdataBytes[0], pdataBytes.len)
    let pdataPadding = int(pdataRawSize) - pdataBytes.len
    if pdataPadding > 0:
      var zeros = newSeq[byte](pdataPadding)
      f.writeData(unsafeAddr zeros[0], pdataPadding)

  f.close()

  # On Windows, no need to set execute permission (it's in the PE headers)
  when defined(windows):
    discard
  else:
    # When cross-compiling, still useful to mark as executable
    let perms = {fpUserExec, fpGroupExec, fpOthersExec, fpUserRead, fpUserWrite}
    setFilePermissions(outfile, perms)

