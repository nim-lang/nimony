
import deps/myimp


foo(1)

bar(1)

template declareBroken() {.untyped.} =
  type Broken {.inject.} = object
  proc broken(): int {.inject.} = "wrong"

declareBroken()
