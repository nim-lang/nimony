# An overloaded routine passed where a `proc` type is expected resolves to the
# unique overload whose signature matches the parameter type. nim-lang/nimony#1973
import std/syncio

func combine(a, b: int): int = a * b
func combine(a, b: string): int = a.len + b.len

proc applyInt(f: proc (a, b: int): int): int = f(6, 7)
proc applyStr(f: proc (a, b: string): int): int = f("ab", "cde")

echo applyInt(combine)   # int overload: 6 * 7
echo applyStr(combine)   # string overload: 2 + 3

# a template has no address: of a template and a proc with the same signature,
# the proc is the routine value (planetis-m/nimony-bugs-llms#631)
template mul(a, b: int): int = a + b
proc mul(a, b: int): int = a * b
let m: proc (a, b: int): int {.nimcall.} = mul
echo applyInt(mul), " ", m(2, 3)

# so is an explicit instantiation of the two
template pick[T](x: T): string = "template"
proc pick[T](x: T): string = "proc"
let t = pick[int]
echo t(5)
