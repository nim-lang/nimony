## Module plugin: a user-defined effect checked across modules. A routine that
## calls a routine tagged {.tags: [LogEffect].} must be tagged itself. The
## callee may be declared in an imported module: the plugin loads that module
## with `loadForeignModule` and reads the pragmas of the callee from it.
import plugins
import std/syncio

type
  Info = object
    sym: SymId
    tagged: bool
    body: NifCursor
  Loaded = object
    suffix: string
    m: ForeignModule

proc hasLogTag(pragmas: NifCursor): bool =
  result = false
  var p = pragmas
  if p.kind != TagLit: return
  p.into:
    while p.hasMore:
      if p.kind == TagLit and tagText(p) == "tags":
        var t = p
        t.into:
          while t.hasMore:
            var b = t
            if b.kind == TagLit:
              b.into:
                while b.hasMore:
                  if eqIdent(b, "LogEffect"): result = true
                  skip b
            skip t
      skip p

proc isTaggedCallee(infos: seq[Info]; cache: var seq[Loaded]; s: SymId): bool =
  result = false
  for i in infos:
    if i.sym == s: return i.tagged
  let suffix = symModule(s)
  var at = -1
  for k in 0 ..< cache.len:
    if cache[k].suffix == suffix: at = k
  if at < 0:
    cache.add Loaded(suffix: suffix, m: loadForeignModule(suffix))
    at = cache.len - 1
  let d = findRoutine(cache[at].m, s)
  if d.hasMore: result = hasLogTag(asRoutine(d).pragmas)

proc findViolation(infos: seq[Info]; cache: var seq[Loaded]; n: NifCursor;
                   bad: var NifCursor): bool =
  result = false
  if n.kind != TagLit: return
  let tg = tagText(n)
  if tg == "call" or tg == "cmd":
    let c = firstChild(n)
    if c.kind == Symbol and isTaggedCallee(infos, cache, c.symId):
      bad = n
      return true
  var m = n
  m.into:
    while m.hasMore:
      if findViolation(infos, cache, m, bad): return true
      skip m

proc errorModule(msg: string; at: NifCursor): NifBuilder =
  result = createTree()
  result.openTree("stmts")
  result.addTree errorTree(msg, at)
  result.closeTree()

proc tr(n: NifCursor): NifBuilder =
  var infos: seq[Info] = @[]
  var top = n
  top.into:
    while top.hasMore:
      if top.stmtKind == ProcS:
        let r = asRoutine(top)
        infos.add Info(sym: r.name.symId, tagged: hasLogTag(r.pragmas), body: r.body)
      skip top
  var cache: seq[Loaded] = @[]
  for i in infos:
    if not i.tagged:
      var bad = i.body
      if findViolation(infos, cache, i.body, bad):
        return errorModule("effect LogEffect not declared: " & symBasename(i.sym) &
          " calls a LogEffect routine; add {.tags: [LogEffect].}", bad)
  result = createTree()
  result.addSubtree n

saveTree tr(loadPluginInput())
