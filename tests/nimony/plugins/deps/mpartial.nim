## `Partial(T)`: TypeScript's `Partial<T>` as a nimony type plugin.
## Input: `(stmts Partial <type>)`; for an object type, asks for its
## declaration and returns `(tuple (kv f (at Option F))*)`.
import plugins

const BodySlot = 4

proc slot(decl: NifCursor; idx: int): NifCursor =
  result = firstChild(decl)
  for _ in 0 ..< idx: skip result

proc findDecl(defs: NifCursor; s: SymId; found: var bool): NifCursor =
  result = defs
  found = false
  var n = defs
  if n.stmtKind == StmtsS:
    n.into:
      while n.hasMore:
        if not found and slot(n, 0).symId == s:
          result = n
          found = true
        skip n

proc tr(n, defs: NifCursor): NifBuilder =
  var arg = callArgs(n)
  if arg.typeKind == TypedescT: arg = firstChild(arg)
  if arg.kind != Symbol:
    return errorTree("Partial expects an object type", n)
  var found = false
  let decl = findDecl(defs, arg.symId, found)
  if not found:
    return needTypes(arg.symId)
  if decl.otherKind in {TypevarU, StaticTypevarU}:
    return deferExpansion()
  var body = slot(decl, BodySlot)
  if body.typeKind != ObjectT:
    return errorTree("Partial expects an object type", n)
  result = createTree()
  result.openTree("tuple")
  body.into:
    skip body # base type
    while body.hasMore:
      if body.otherKind == FldU:
        var f = firstChild(body)
        let name = symBasename(f.symId)
        for _ in 0 ..< 3: skip f
        result.openTree("kv")
        result.addIdent(name)
        result.openTree("at")
        result.addIdent("Option")
        result.addSubtree f
        result.closeTree()
        result.closeTree()
        skip body
      else:
        return errorTree("Partial supports plain fields only (no case or inheritance)", n)
  result.closeTree()

saveTree tr(loadPluginInput(), loadTypeDefinitions())
