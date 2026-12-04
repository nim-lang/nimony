
type
  Listener* {.plugin: "mtypeplugin".} = object
    i*: int
    s*: string

func mkListeners*(): seq[Listener] = @[Listener(i: 7, s: "first")]
