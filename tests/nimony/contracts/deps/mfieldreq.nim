type
  State* = object
    value*: int
    r*: range[0..10]
  Outer* = object
    s*: State

func check*(m: State) {.requires: m.value >= 0.} =
  discard
func checkVar*(m: var State) {.requires: m.value >= 0.} =
  discard
func checkRange*(m: State) {.requires: m.r >= 0 and m.r < 11.} =
  discard
func checkNested*(o: Outer) {.requires: o.s.value >= 0.} =
  discard
func checkTwo*(a: State; b: int) {.requires: a.value < b.} =
  discard
