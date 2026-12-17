# A `.passive` method.
import std/syncio
type O = ref object of RootObj
method m(o: O; x: int): int {.base, passive.} = x * 3
iterator c(o: O): int {.closure, sideEffect.} =
  yield o.m(1)
for x in c(O()): echo x
