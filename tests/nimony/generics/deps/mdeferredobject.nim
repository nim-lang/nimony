import plugins

proc transform(def, input: NifCursor): NifBuilder =
  var arg = callArgs(input)
  if arg.kind == TagLit and arg.typeKind == TypedescT:
    arg = firstChild(arg)

  if arg.kind != Symbol:
    return errorTree("expected a named type", input)

  let decl = findDecl(def, arg.symId)
  if not decl.hasMore:
    return needTypes(arg.symId)
  if decl.isTypevarDecl:
    return deferExpansion()

  result = createTree()
  result.addSubtree arg

let input = loadPluginInput()
let defs = loadTypeDefinitions()
saveTree transform(defs, input)
