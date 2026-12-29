# A `.closure` iterator value can reach itself and be looped over from its own
# body. The iterator is running then, not parked at a `yield`: the inner loop
# runs no iteration, and the outer one goes on undisturbed.
import std/syncio
{.feature: "assumeSync".}
type It = iterator (n: int): int {.closure, sideEffect.}
type Box = ref object
  g: nil It
  depth: int
proc run(first: bool) =
  let b = Box(g: nil, depth: 0)
  iterator gen(n: int): int {.closure, sideEffect.} =
    if first:
      inc b.depth
      if b.depth < 4:
        let h = b.g
        if h != nil:
          for x in h(n + 10): echo "inner0 ", x
    yield n
    inc b.depth
    if b.depth < 4:
      let h = b.g
      if h != nil:
        for x in h(n + 10): echo "inner ", x
    yield n + 1
  b.g = gen
  let h = b.g
  if h != nil:
    for x in h(1): echo "outer ", x
  b.g = nil
run(false)
echo "--"
run(true)
echo "end"
