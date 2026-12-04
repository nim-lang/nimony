import deps / mcustompragmas

func withArg() {.importedPragma: true.} =
  discard

func withoutArg() {.importedMarker.} =
  discard

withArg()
withoutArg()
