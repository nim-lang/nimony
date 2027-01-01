import std / macros

type
  E* = object
    v*: seq[int]

template first*(e: E): int = e.v[0]

macro twice*(x: untyped): untyped =
  result = newCall("+", x, x)

func quoted*[T](x: T): string {.magic: AstToStr.}
