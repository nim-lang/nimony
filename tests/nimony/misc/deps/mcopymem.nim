import std/typetraits

type
  Res* = object
    h: int
  Plain* = object
    h: int

func `=destroy`*(r: Res) = discard
func `=wasMoved`*(r: var Res) = r.h = 0

# `supportsCopyMem` called like a proc must still be folded by sem, in every
# position, not only where its argument happens to be checked a second time.
const resIsPlain* = supportsCopyMem(Res)

func plainIsPlain*(): bool = supportsCopyMem(Plain)

func viaWhen*(): string =
  when supportsCopyMem(Res): result = "copyMem"
  else: result = "hooks"
