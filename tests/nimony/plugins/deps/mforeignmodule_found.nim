## Module plugin: reports whether `loadForeignModule` finds the module of each
## routine the module calls but does not define. The report is appended to the
## module as `echo` calls, so it appears in the program's output.
import plugins

type Seen = object
  base: string
  suffix: string

proc collect(infos: seq[SymId]; n: NifCursor; acc: var seq[Seen]) =
  if n.kind != TagLit: return
  let tg = tagText(n)
  if tg == "call" or tg == "cmd":
    let c = firstChild(n)
    if c.kind == Symbol and c.symId notin infos:
      var known = false
      for s in acc:
        if s.base == symBasename(c.symId): known = true
      if not known:
        acc.add Seen(base: symBasename(c.symId), suffix: symModule(c.symId))
  var m = n
  m.into:
    while m.hasMore:
      collect(infos, m, acc)
      skip m

proc tr(n: NifCursor): NifBuilder =
  var local: seq[SymId] = @[]
  var top = n
  top.into:
    while top.hasMore:
      if top.stmtKind == ProcS: local.add asRoutine(top).name.symId
      skip top
  var seen: seq[Seen] = @[]
  collect(local, n, seen)
  result = createTree()
  result.withTree StmtsS, n.info:
    var body = firstChild(n)
    while body.hasMore:
      result.takeTree body
    for s in seen:
      result.withTree CallS, n.info:
        result.addIdent "echo"
        result.addStrLit s.base & " found: " & $loadForeignModule(s.suffix).found

saveTree tr(loadPluginInput())
