# Helper module of tmacro_twocallers.nim.
import std/macros
macro same*(x: untyped): untyped =
  result = x
