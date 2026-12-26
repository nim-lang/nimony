## `Rebind(C, B)`: given a container type C = Head[A] (a generic instance or a
## builtin generic such as seq[A]), return Head[B]. Also `ElemOf(C)` = A via the
## same plugin binary: the template name selects the mode.
import plugins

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
  let mode = pluginName(n)
  var a = callArgs(n)
  if a.typeKind == TypedescT: a = firstChild(a)
  let c = a
  var b = a
  skip b
  if b.typeKind == TypedescT: b = firstChild(b)
  if c.kind == Symbol:
    var found = false
    let decl = findDecl(defs, c.symId, found)
    if not found:
      return needTypes(c.symId)
    if decl.otherKind in {TypevarU, StaticTypevarU}:
      return deferExpansion()
    let tv = slot(decl, 2)
    if tv.typeKind != AtT:
      return errorTree("Rebind: not a generic instance", n)
    var h = firstChild(tv)
    let head = h
    skip h
    result = createTree()
    if mode == "ElemOf":
      result.addSubtree h
    else:
      result.openTree("at")
      result.addSubtree head
      result.addSubtree b
      result.closeTree()
  else:
    # structural type, e.g. (seq int) / (array ...)
    var k = c
    result = createTree()
    if mode == "ElemOf":
      inc k       # tag
      result.addSubtree k
    else:
      result.openTree(tagText(c))
      result.addSubtree b
      result.closeTree()

saveTree tr(loadPluginInput(), loadTypeDefinitions())
