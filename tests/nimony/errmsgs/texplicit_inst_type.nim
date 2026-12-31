# an explicit generic instance used as a value is checked against the expected type
proc gm[T](b: seq[T]): int = b.len
let x: int = gm[int]
let y: proc (a: string): int {.nimcall.} = gm[int]
let z: proc (b: seq[int]): int {.nimcall.} = gm[int]
