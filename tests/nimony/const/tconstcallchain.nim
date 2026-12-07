# A const initializer that calls a proc which calls further procs of the same
# module: the compile-time sub-compile must declare the callees first.
import std/syncio
type V = object
  x, y: float64
func mk(x, y: float64): V = V(x: x, y: y)
func add(a, b: V): V = mk(a.x + b.x, a.y + b.y)
func twice(a: V): V = add(a, a)
type E = enum ea, eb
func pick(): set[E] = {eb}
const c = twice(mk(1.5, 2.0))
const s = pick()
echo c.x, " ", c.y, " ", eb in s

# A method call on a string literal in the called proc: the literal must reach
# the sub-compile unchanged (#219 of nimony-bugs-llms).
func twiceStr(s: string): string = s & s
func lit(): string = "ab".twiceStr
const l = lit()
echo l

# A value of an inheritable type: the inherited fields are named by `kv`s with
# their inheritance depth, as in sem's constructors (#142 of nimony-bugs-llms).
type
  Base = object of RootObj
    bx: int
  Child = object of Base
    cy: int
func mkChild(): Child = Child(bx: 1, cy: 2)
const child = mkChild()
const direct = Child(bx: 3, cy: 4)
echo child.bx, child.cy, direct.bx, direct.cy

# An array whose index type does not start at 0: a range, and an enum whose
# first value is 1.
type E1 = enum e1 = 1, e2 = 2
func mkLow(): array[3..5, int] = [10, 20, 30]
func mkEnum(): array[E1, int] = [7, 8]
const low3 = mkLow()
const byEnum = mkEnum()
echo low3[3], low3[5], byEnum[e1], byEnum[e2]

# A called proc named like a module: the module symbol the name also finds is
# not copied as a declaration.
func system(x: int): int = x
func viaSystem(): int = system(4)
const sys = viaSystem()
echo sys

# 64-bit results wider than a 32-bit target's `int` come back unchanged.
func next64(x: int64): int64 = x + 1
func nextU64(x: uint64): uint64 = x + 1
const wide = (next64(5_000_000_000'i64), nextU64(5_000_000_000'u64))
echo wide[0], " ", wide[1]
