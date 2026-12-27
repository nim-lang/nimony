import std/[syncio, vectors, math]
import mcyc6_a {.cyclic.}

proc sumB*(): float =
  let v = vec2(10.0, 20.0) + vec2(1.0, 2.0)
  v[1]

proc useA*() = echo "a: ", sumA()
