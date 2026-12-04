{.pragma: customPragma, noinit, discardable, tags: [].}

func foo(): int {.customPragma.} = discard

foo()
