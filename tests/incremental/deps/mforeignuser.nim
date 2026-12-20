# Plugin for the incremental suite's foreign-module phase: it loads the module
# that defines `foreignLog` with `loadForeignModule`, which records the file it
# read so that the compiler reruns the plugin when that module changes.
import plugins

proc verdict(n: NifCursor): string =
  result = "foreign missing"
  var top = n
  top.into:
    while top.hasMore:
      if top.kind == TagLit and top.stmtKind == CallS:
        let c = firstChild(top)
        if c.kind == Symbol and symBasename(c.symId) == "foreignLog":
          let d = findRoutine(loadForeignModule(c.symId), c.symId)
          if d.hasMore:
            result = if asRoutine(d).pragmas.kind == TagLit: "foreign tagged"
                     else: "foreign plain"
      skip top

proc tr(n: NifCursor): NifBuilder =
  result = createTree()
  result.withTree StmtsS, n.info:
    var body = firstChild(n)
    while body.hasMore:
      result.takeTree body
    result.withTree CallS, n.info:
      result.addIdent "echo"
      result.addStrLit verdict(n)

saveTree tr(loadPluginInput())
