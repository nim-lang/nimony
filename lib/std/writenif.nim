# Helper routines for generating NIF code. Used by the `exprexec` module.

# `outp` is the compile-time evaluator's output file; it runs single threaded.
{.feature: "assumeSync".}

import std/[syncio, math, formatfloat]

var outp: File

proc setup*(filename: string) =
  outp = open(filename, fmWrite)

proc teardown*() =
  close(outp)

proc raised*() =
  write stderr, "the evaluation raised an exception"
  quit 1

# all atoms must start with a space, keeps the logic simple

proc writeNifFloat*(f: float) =
  case classify(f)
  of fcInf: write(outp, "(inf)")
  of fcNan: write(outp, "(nan)")
  of fcNegInf: write(outp, "(neginf)")
  of fcNegZero: write(outp, " -0.0")
  of fcNormal, fcSubnormal, fcZero:
    write(outp, " ")
    var buf = newStringOfCap(32)
    buf.addFloat f
    for i in 0 ..< buf.len:
      if buf[i] == 'e': buf[i] = 'E'
    write(outp, buf)

proc writeNifInt*(i: int64) =
  write(outp, " ")
  write(outp, i)

proc writeNifUInt*(u: uint64) =
  write(outp, " ")
  write(outp, u)
  write(outp, "u")

proc writeNifBool*(b: bool) =
  if b:
    write(outp, "(true)")
  else:
    write(outp, "(false)")

const
  ControlChars* = {'(', ')', '[', ']', '{', '}', '~', '#', '\'', '"', '\\', ':', '@'}

proc escape(c: char) =
  const HexChars = "0123456789ABCDEF"
  var n = int(c)
  write(outp, "\\")
  write(outp, HexChars[n shr 4 and 0xF])
  write(outp, HexChars[n and 0xF])

template needsEscape(c: char): bool = c < ' ' or c in ControlChars

proc writeNifChar*(c: char) =
  write(outp, " '")
  if c.needsEscape:
    escape c
  else:
    write(outp, c)
  write(outp, "'")

proc writeNifRaw*(s: string) =
  write(outp, s)

proc writeNifStr*(s: string) =
  write(outp, " \"")
  for c in s.items:
    if c.needsEscape:
      escape c
    else:
      write(outp, c)
  write(outp, "\"")

proc writeNifCstr*(s: nil cstring) =
  ## Writes a `cstring` like the string literal it stands for: the const it
  ## initializes supplies the type.
  if s == nil:
    write(outp, "(nil)")
  else:
    writeNifStr($s)

proc writeNifSymbol*(s: string) =
  write(outp, " ")
  if s.len > 0:
    let c = s[0]
    if c in {' ', '.', '0'..'9', '+', '-', '~'} or c.needsEscape:
      escape c
    else:
      write(outp, c)
    for i in 1..<s.len:
      let c = s[i]
      # Symbols imported from C can have a space like "struct foo".
      if c == ' ' or c.needsEscape:
        escape c
      else:
        write(outp, c)

proc writeNifParLe*(tag: string) =
  write(outp, "(")
  write(outp, tag)

proc writeNifParRi*() =
  write(outp, ")")
