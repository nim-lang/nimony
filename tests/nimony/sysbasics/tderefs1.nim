proc foo(): int =
  234

proc bar(x: var int) =
  let m {.used.} = x

bar(foo())