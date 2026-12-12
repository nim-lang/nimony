type Plain* = proc (x: int): int {.nimcall.}
proc dbl*(x: int): int = x * 2
let fromPlain* = @[Plain(dbl)]
