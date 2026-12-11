import std / syncio

# A `.passive` routine that is not a `proc` used as a passive proc value:
# its `init` wrapper must be taken, not its state proc. A method value
# dispatches like a call of it (llms#717).

type
  B = ref object of RootObj
  D = ref object of B
  H = proc (x: int): int {.passive.}
  M = proc (b: B; x: int): int {.passive.}

func add10(x: int): int {.passive.} =
  result = x + 10

method add30(b: B; x: int): int {.passive, base.} =
  result = x + 30

method add30(b: D; x: int): int {.passive.} =
  result = x + 40

var hs: array[1, H] = [add10]
var ms: array[1, M] = [add30]

proc main() {.passive.} =
  {.cast(assumeSync).}:
    let h = hs[0]
    let m = ms[0]
  echo h(1)
  echo m(B(), 1)
  echo m(D(), 1)

main()
