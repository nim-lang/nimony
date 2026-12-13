import plugins

func emitAny(dest: var NifBuilder) {.ensuresNif: addedAny(dest).} =
  discard

func emitNested(dest: var NifBuilder) {.ensuresNif: addedNested(dest).} =
  discard

var dest = createTree()
emitAny(dest)
emitNested(dest)
