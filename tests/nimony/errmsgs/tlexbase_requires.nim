{.feature: "staticContracts".}
# std/lexbase's handleCR/handleLF/handleRefillChar require `pos >= 0`; reading
# through `charAt` proves nothing about `pos` (`handleRefill` is the guarded way).
import std/lexbase

proc unproven(L: var BaseLexer; pos: int): int =
  result = pos
  if charAt(L.buf, pos) == '\L': result = handleLF(L, pos)
