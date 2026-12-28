# A write at the end of a long call chain belongs to the summary of every proc
# in the chain: CSE must not reuse `p.a` across the call to its head.

import std/syncio

type
  B = object
    a, b: int

# callers first
proc d1(q: ptr B) {.noinline.}
proc d2(q: ptr B) {.noinline.}
proc d3(q: ptr B) {.noinline.}
proc d4(q: ptr B) {.noinline.}
proc d5(q: ptr B) {.noinline.}
proc d6(q: ptr B) {.noinline.}
proc d7(q: ptr B) {.noinline.}
proc d8(q: ptr B) {.noinline.}
proc d9(q: ptr B) {.noinline.}
proc d10(q: ptr B) {.noinline.}
proc d11(q: ptr B) {.noinline.}
proc d12(q: ptr B) {.noinline.}
proc d13(q: ptr B) {.noinline.}
proc d14(q: ptr B) {.noinline.}
proc d15(q: ptr B) {.noinline.}
proc d16(q: ptr B) {.noinline.}
proc d17(q: ptr B) {.noinline.}
proc d18(q: ptr B) {.noinline.}
proc d19(q: ptr B) {.noinline.}
proc d20(q: ptr B) {.noinline.}
proc d21(q: ptr B) {.noinline.}
proc d22(q: ptr B) {.noinline.}
proc d23(q: ptr B) {.noinline.}
proc d0(q: ptr B) {.noinline.} = d1(q)
proc d1(q: ptr B) {.noinline.} = d2(q)
proc d2(q: ptr B) {.noinline.} = d3(q)
proc d3(q: ptr B) {.noinline.} = d4(q)
proc d4(q: ptr B) {.noinline.} = d5(q)
proc d5(q: ptr B) {.noinline.} = d6(q)
proc d6(q: ptr B) {.noinline.} = d7(q)
proc d7(q: ptr B) {.noinline.} = d8(q)
proc d8(q: ptr B) {.noinline.} = d9(q)
proc d9(q: ptr B) {.noinline.} = d10(q)
proc d10(q: ptr B) {.noinline.} = d11(q)
proc d11(q: ptr B) {.noinline.} = d12(q)
proc d12(q: ptr B) {.noinline.} = d13(q)
proc d13(q: ptr B) {.noinline.} = d14(q)
proc d14(q: ptr B) {.noinline.} = d15(q)
proc d15(q: ptr B) {.noinline.} = d16(q)
proc d16(q: ptr B) {.noinline.} = d17(q)
proc d17(q: ptr B) {.noinline.} = d18(q)
proc d18(q: ptr B) {.noinline.} = d19(q)
proc d19(q: ptr B) {.noinline.} = d20(q)
proc d20(q: ptr B) {.noinline.} = d21(q)
proc d21(q: ptr B) {.noinline.} = d22(q)
proc d22(q: ptr B) {.noinline.} = d23(q)
proc d23(q: ptr B) {.noinline.} = q.a = 5

# callees first
proc u23(q: ptr B) {.noinline.} = q.a = 5
proc u22(q: ptr B) {.noinline.} = u23(q)
proc u21(q: ptr B) {.noinline.} = u22(q)
proc u20(q: ptr B) {.noinline.} = u21(q)
proc u19(q: ptr B) {.noinline.} = u20(q)
proc u18(q: ptr B) {.noinline.} = u19(q)
proc u17(q: ptr B) {.noinline.} = u18(q)
proc u16(q: ptr B) {.noinline.} = u17(q)
proc u15(q: ptr B) {.noinline.} = u16(q)
proc u14(q: ptr B) {.noinline.} = u15(q)
proc u13(q: ptr B) {.noinline.} = u14(q)
proc u12(q: ptr B) {.noinline.} = u13(q)
proc u11(q: ptr B) {.noinline.} = u12(q)
proc u10(q: ptr B) {.noinline.} = u11(q)
proc u9(q: ptr B) {.noinline.} = u10(q)
proc u8(q: ptr B) {.noinline.} = u9(q)
proc u7(q: ptr B) {.noinline.} = u8(q)
proc u6(q: ptr B) {.noinline.} = u7(q)
proc u5(q: ptr B) {.noinline.} = u6(q)
proc u4(q: ptr B) {.noinline.} = u5(q)
proc u3(q: ptr B) {.noinline.} = u4(q)
proc u2(q: ptr B) {.noinline.} = u3(q)
proc u1(q: ptr B) {.noinline.} = u2(q)
proc u0(q: ptr B) {.noinline.} = u1(q)

# the last proc calls the first
proc c1(q: ptr B; n: int) {.noinline.}
proc c2(q: ptr B; n: int) {.noinline.}
proc c3(q: ptr B; n: int) {.noinline.}
proc c4(q: ptr B; n: int) {.noinline.}
proc c5(q: ptr B; n: int) {.noinline.}
proc c6(q: ptr B; n: int) {.noinline.}
proc c7(q: ptr B; n: int) {.noinline.}
proc c8(q: ptr B; n: int) {.noinline.}
proc c9(q: ptr B; n: int) {.noinline.}
proc c10(q: ptr B; n: int) {.noinline.}
proc c11(q: ptr B; n: int) {.noinline.}
proc c12(q: ptr B; n: int) {.noinline.}
proc c13(q: ptr B; n: int) {.noinline.}
proc c14(q: ptr B; n: int) {.noinline.}
proc c15(q: ptr B; n: int) {.noinline.}
proc c16(q: ptr B; n: int) {.noinline.}
proc c17(q: ptr B; n: int) {.noinline.}
proc c18(q: ptr B; n: int) {.noinline.}
proc c19(q: ptr B; n: int) {.noinline.}
proc c20(q: ptr B; n: int) {.noinline.}
proc c21(q: ptr B; n: int) {.noinline.}
proc c22(q: ptr B; n: int) {.noinline.}
proc c23(q: ptr B; n: int) {.noinline.}
proc c0(q: ptr B; n: int) {.noinline.} = c1(q, n)
proc c1(q: ptr B; n: int) {.noinline.} = c2(q, n)
proc c2(q: ptr B; n: int) {.noinline.} = c3(q, n)
proc c3(q: ptr B; n: int) {.noinline.} = c4(q, n)
proc c4(q: ptr B; n: int) {.noinline.} = c5(q, n)
proc c5(q: ptr B; n: int) {.noinline.} = c6(q, n)
proc c6(q: ptr B; n: int) {.noinline.} = c7(q, n)
proc c7(q: ptr B; n: int) {.noinline.} = c8(q, n)
proc c8(q: ptr B; n: int) {.noinline.} = c9(q, n)
proc c9(q: ptr B; n: int) {.noinline.} = c10(q, n)
proc c10(q: ptr B; n: int) {.noinline.} = c11(q, n)
proc c11(q: ptr B; n: int) {.noinline.} = c12(q, n)
proc c12(q: ptr B; n: int) {.noinline.} = c13(q, n)
proc c13(q: ptr B; n: int) {.noinline.} = c14(q, n)
proc c14(q: ptr B; n: int) {.noinline.} = c15(q, n)
proc c15(q: ptr B; n: int) {.noinline.} = c16(q, n)
proc c16(q: ptr B; n: int) {.noinline.} = c17(q, n)
proc c17(q: ptr B; n: int) {.noinline.} = c18(q, n)
proc c18(q: ptr B; n: int) {.noinline.} = c19(q, n)
proc c19(q: ptr B; n: int) {.noinline.} = c20(q, n)
proc c20(q: ptr B; n: int) {.noinline.} = c21(q, n)
proc c21(q: ptr B; n: int) {.noinline.} = c22(q, n)
proc c22(q: ptr B; n: int) {.noinline.} = c23(q, n)
proc c23(q: ptr B; n: int) {.noinline.} =
  if n > 0: c0(q, n - 1)
  else: q.a = 5

proc callersFirst(p: ptr B): int {.noinline.} =
  let x = p.a
  d0(p)
  result = p.a - x

proc calleesFirst(p: ptr B): int {.noinline.} =
  let x = p.a
  u0(p)
  result = p.a - x

proc cycle(p: ptr B): int {.noinline.} =
  let x = p.a
  c0(p, 2)
  result = p.a - x

var g = B(a: 1, b: 2)
echo callersFirst(addr g)
g.a = 1
echo calleesFirst(addr g)
g.a = 1
echo cycle(addr g)
