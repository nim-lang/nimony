import plugins
# Asks for the declaration of `foo`, a proc: no declaration is shipped for it,
# so the plugin asks again and the exchange fails.
proc findFoo(n: NifCursor; r: var SymId) =
  var c = n
  if c.kind == TagLit:
    c.into:
      while c.hasMore:
        findFoo(c, r); skip c
  elif c.kind == Symbol and symBasename(c.symId) == "foo": r = c.symId
var inp = loadPluginInput()
var defs = loadTypeDefinitions()
var foo = default(SymId)
findFoo(inp, foo)
if not findDecl(defs, foo).hasMore:
  saveTree(needTypes(foo))
else:
  var t = createTree()
  t.withTree StmtsS, inp.info:
    var ch = firstChild(inp)
    while ch.hasMore: t.takeTree ch
  saveTree(t)
