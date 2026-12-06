import std/syncio

# A `yield` in a checked template belongs to the iterator it expands into.
template y(e: untyped) = yield e
template y2(a, b: untyped) =
  yield a
  yield b
template ny(e: untyped) = y(e)

iterator inl(): int =
  y 1
  y2 2, 3
  ny 4

iterator clo(): string {.closure.} =
  y "a"
  y2 "b", "c"

for x in inl(): echo x
for s in clo(): echo s
