import std/[syncio, vectors, math]
import mcyc6_b {.cyclic.}

proc sumA*(): float =
  let v = vec2(1.0, 2.0) + vec2(3.0, 4.0)
  v[0]

proc useB*() = echo "b: ", sumB()
