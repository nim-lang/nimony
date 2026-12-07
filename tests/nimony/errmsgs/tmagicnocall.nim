import std/syncio
echo astToStr
echo typeof
let s = astToStr
# a template, a macro and a magic have no address (planetis-m/nimony-bugs-llms#631)
template tw(x, y: int32): int32 = x + y
macro mw(x, y: untyped): untyped = x
let t: proc (x, y: int32): int32 {.nimcall.} = tw
let m = mw
let p: proc (a, b: int): int {.nimcall.} = `+`
# neither has an explicit instantiation, and of two procs it names neither
template tg[T](x: T): T = x
let g = tg[int]
proc pg[T](x: T): T = x
proc pg[T](x: T; y: int): T = x
let h = pg[int]
