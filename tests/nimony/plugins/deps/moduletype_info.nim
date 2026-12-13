import plugins
import std/[syncio, assertions]

proc collectSyms(n: NifCursor; syms: var seq[SymId]) =
  var c = n
  if c.kind == TagLit:
    c.into:
      while c.hasMore:
        collectSyms(c, syms)
        skip c
  elif c.kind == Symbol:
    syms.add c.symId

proc main() =
  var inp = loadPluginInput()
  var defs = loadTypeDefinitions()
  var defCount = 0
  var d = defs
  if d.kind == TagLit:
    d.into:
      while d.hasMore:
        inc defCount

        # Check that the module plugin received type info
        assert d.stmtKind == TypeS
        skip d
  if defCount == 0:
    var syms: seq[SymId] = @[]
    var c = inp
    if c.kind == TagLit:
      c.into:
        while c.hasMore:
          collectSyms(c, syms)
          skip c
    var filtered: seq[SymId] = @[]
    for s in syms:
      let name = symBasename(s)
      if name == "seq" or name == "Box":
        var seen = false
        for f in filtered:
          if f == s: seen = true
        if not seen:
          filtered.add s
    if filtered.len > 0:
      saveTree(needTypes(filtered))
      return
  var outTree = createTree()
  outTree.takeTree inp
  saveTree(outTree)
main()