
type
  Elf64_Addr* = uint64
  Elf64_Off* = uint64
  Elf64_Half* = uint16
  Elf64_Word* = uint32
  Elf64_Sword* = int32
  Elf64_Xword* = uint64
  Elf64_Sxword* = int64

  Elf64_Ehdr* = object
    e_ident*: array[16, byte]
    e_type*: Elf64_Half
    e_machine*: Elf64_Half
    e_version*: Elf64_Word
    e_entry*: Elf64_Addr
    e_phoff*: Elf64_Off
    e_shoff*: Elf64_Off
    e_flags*: Elf64_Word
    e_ehsize*: Elf64_Half
    e_phentsize*: Elf64_Half
    e_phnum*: Elf64_Half
    e_shentsize*: Elf64_Half
    e_shnum*: Elf64_Half
    e_shstrndx*: Elf64_Half

  Elf64_Phdr* = object
    p_type*: Elf64_Word
    p_flags*: Elf64_Word
    p_offset*: Elf64_Off
    p_vaddr*: Elf64_Addr
    p_paddr*: Elf64_Addr
    p_filesz*: Elf64_Xword
    p_memsz*: Elf64_Xword
    p_align*: Elf64_Xword

  Elf64_Sym* = object
    ## A `.symtab` entry. The field ORDER is the ELF64 one (name, info, other,
    ## shndx, value, size) — not the ELF32 one, which puts value/size first; the
    ## two are a classic source of symbol tables that read as garbage.
    st_name*: Elf64_Word
    st_info*: uint8
    st_other*: uint8
    st_shndx*: Elf64_Half
    st_value*: Elf64_Addr
    st_size*: Elf64_Xword

  Elf64_Rela* = object
    r_offset*: Elf64_Addr
    r_info*: Elf64_Xword        ## symbol index << 32 | type
    r_addend*: Elf64_Sxword

  Elf64_Shdr* = object
    sh_name*: Elf64_Word
    sh_type*: Elf64_Word
    sh_flags*: Elf64_Xword
    sh_addr*: Elf64_Addr
    sh_offset*: Elf64_Off
    sh_size*: Elf64_Xword
    sh_link*: Elf64_Word
    sh_info*: Elf64_Word
    sh_addralign*: Elf64_Xword
    sh_entsize*: Elf64_Xword

const
  EI_MAG0 = 0
  EI_MAG1 = 1
  EI_MAG2 = 2
  EI_MAG3 = 3
  EI_CLASS = 4
  EI_DATA = 5
  EI_VERSION = 6
  EI_OSABI* = 7
  EI_ABIVERSION = 8

  ELFMAG0 = 0x7f.byte
  ELFMAG1 = 'E'.byte
  ELFMAG2 = 'L'.byte
  ELFMAG3 = 'F'.byte

  ELFCLASS64 = 2.byte
  ELFDATA2LSB = 1.byte
  EV_CURRENT = 1.byte
  ELFOSABI_SYSV = 0.byte # Or ELFOSABI_LINUX
  ELFOSABI_FREEBSD* = 9.byte ## how FreeBSD's kernel recognises a static image
                             ## as its own (it has no `.note.tag` to go by)

  ET_REL* = 1.Elf64_Half
  ET_EXEC* = 2.Elf64_Half
  EM_X86_64* = 62.Elf64_Half
  EM_AARCH64* = 183.Elf64_Half

  PT_LOAD* = 1.Elf64_Word
  PT_DYNAMIC* = 2.Elf64_Word
  PT_INTERP* = 3.Elf64_Word
  PT_TLS* = 7.Elf64_Word
  PT_GNU_STACK* = 0x6474e551.Elf64_Word
  PF_X* = 1.Elf64_Word
  PF_W* = 2.Elf64_Word
  PF_R* = 4.Elf64_Word

  # Section types
  SHT_NULL* = 0.Elf64_Word
  SHT_PROGBITS* = 1.Elf64_Word
  SHT_SYMTAB* = 2.Elf64_Word
  SHT_STRTAB* = 3.Elf64_Word
  SHT_RELA* = 4.Elf64_Word
  SHT_NOBITS* = 8.Elf64_Word

  # Section flags
  SHF_WRITE* = 1.Elf64_Xword
  SHF_ALLOC* = 2.Elf64_Xword
  SHF_EXECINSTR* = 4.Elf64_Xword
  SHF_INFO_LINK* = 0x40.Elf64_Xword
  SHF_TLS* = 0x400.Elf64_Xword

  # What the dynamic linker is told, as pairs of a tag and a value
  DT_NULL* = 0'u64
  DT_NEEDED* = 1'u64
  DT_STRTAB* = 5'u64
  DT_SYMTAB* = 6'u64
  DT_RELA* = 7'u64
  DT_RELASZ* = 8'u64
  DT_RELAENT* = 9'u64
  DT_STRSZ* = 10'u64
  DT_SYMENT* = 11'u64
  DT_DEBUG* = 21'u64      ## filled in by the dynamic linker, for a debugger

  # Symbol binding / type, packed into `st_info` as `(bind shl 4) or typ`.
  STB_LOCAL* = 0'u8
  STB_GLOBAL* = 1'u8
  STT_NOTYPE* = 0'u8
  STT_OBJECT* = 1'u8
  STT_FUNC* = 2'u8
  STT_SECTION* = 3'u8
  STT_TLS* = 6'u8

  # x86-64 psABI relocation types (the ones a relocatable object from nifasm uses).
  R_X86_64_64* = 1'u32          ## S + A, 64-bit absolute
  R_X86_64_PC32* = 2'u32        ## S + A - P
  R_X86_64_GLOB_DAT* = 6'u32     ## S, into a slot the dynamic linker fills
  R_X86_64_TPOFF32* = 23'u32    ## offset in the static TLS block (local exec)
  R_X86_64_GOTPCRELX* = 41'u32  ## G + GOT + A - P, relaxable `call *sym@GOTPCREL(%rip)`

proc initHeader*(entry: uint64; machine: Elf64_Half): Elf64_Ehdr =
  result = default(Elf64_Ehdr)
  result.e_ident[EI_MAG0] = ELFMAG0
  result.e_ident[EI_MAG1] = ELFMAG1
  result.e_ident[EI_MAG2] = ELFMAG2
  result.e_ident[EI_MAG3] = ELFMAG3
  result.e_ident[EI_CLASS] = ELFCLASS64
  result.e_ident[EI_DATA] = ELFDATA2LSB
  result.e_ident[EI_VERSION] = EV_CURRENT
  result.e_ident[EI_OSABI] = ELFOSABI_SYSV
  result.e_ident[EI_ABIVERSION] = 0

  result.e_type = ET_EXEC
  result.e_machine = machine
  result.e_version = 1
  result.e_entry = entry
  result.e_phoff = 64 # Immediately after header
  result.e_shoff = 0
  result.e_flags = 0
  result.e_ehsize = 64
  result.e_phentsize = 56 # sizeof(Elf64_Phdr)
  result.e_phnum = 1
  result.e_shentsize = 64
  result.e_shnum = 0
  result.e_shstrndx = 0

proc initPhdr*(offset, vaddr, filesz, memsz: uint64; flags: uint32): Elf64_Phdr =
  result = default(Elf64_Phdr)
  result.p_type = PT_LOAD
  result.p_flags = flags
  result.p_offset = offset
  result.p_vaddr = vaddr
  result.p_paddr = vaddr
  result.p_filesz = filesz
  result.p_memsz = memsz
  result.p_align = 0x1000

proc initShdr*(name, typ, flags, address, offset, size, link, info, addralign, entsize: uint64): Elf64_Shdr =
  result = default(Elf64_Shdr)
  result.sh_name = name.Elf64_Word
  result.sh_type = typ.Elf64_Word
  result.sh_flags = flags.Elf64_Xword
  result.sh_addr = address.Elf64_Addr
  result.sh_offset = offset.Elf64_Off
  result.sh_size = size.Elf64_Xword
  result.sh_link = link.Elf64_Word
  result.sh_info = info.Elf64_Word
  result.sh_addralign = addralign.Elf64_Xword
  result.sh_entsize = entsize.Elf64_Xword

