## Plugin backing `std/typetraits`. One binary serves every trait in that
## module; `pluginName` says which template was called.
##
## Input 1 (`loadPluginInput`):  `(stmts <traitName> <type>)`
## Input 2 (`loadTypeDefinitions`): the declarations this plugin has asked for,
##   `(stmts (type :Sym <export> <typevars> <pragmas> <body>)*)`, empty at first.
##
## Structural types (`ptr`, `array`, `tuple`, …) arrive expanded in input 1, but
## a nominal one arrives as a bare `Symbol` — and a plugin, running in its own
## process, cannot look it up. So it asks: `needTypes(sym)` makes the compiler
## append that declaration and run the plugin again. `distinctBase` of a chain
## therefore takes one round per `distinct` layer, each asking only for the
## symbol it just uncovered.

import plugins
import typetraits_render

proc isTypevar(defs: NifCursor; s: SymId): bool =
  ## The compiler answers a request for a type variable with its `(typevar …)`
  ## declaration, so this is a positive test. Inferring "typevar" from a symbol's
  ## absence would instead report every not-yet-requested type as one.
  isTypevarDecl(findDecl(defs, s))

proc collectUnknown(defs: NifCursor; n: NifCursor; missing: var seq[SymId];
                    instanceArgs: bool) =
  ## Every symbol in `n` that has not been provided yet. Collected across the
  ## whole argument, so one request covers a level instead of one round each.
  var n = n
  if n.kind == Symbol:
    let decl = findDecl(defs, n.symId)
    if not decl.hasMore:
      missing.add n.symId
    elif instanceArgs and decl.stmtKind == TypeS and asTypeDecl(decl).typevars.typeKind == AtT:
      # A generic instance: `$` renders its arguments, so they are needed too.
      collectUnknown(defs, asTypeDecl(decl).typevars, missing, instanceArgs)
  elif n.kind == TagLit:
    n.into:
      while n.hasMore:
        collectUnknown(defs, n, missing, instanceArgs)
        skip n

proc unwrap(n: NifCursor): NifCursor =
  ## `typeof(x)` reaches a plugin as `(typedesc X)` while a written-out type
  ## expression does not, so normalize before looking at the type itself.
  result = n
  if result.typeKind == TypedescT:
    result = firstChild(result)

proc distinctBase(defs, arg: NifCursor; recursive: bool;
                  missing: var seq[SymId]): NifCursor =
  ## Peels `distinct` layers. Non-distinct types pass through unchanged, which
  ## is what makes `distinctBase(int) is int` hold. Stops and records a request
  ## when it uncovers a symbol it has not been given yet.
  result = arg
  var fuel = 100
  while fuel > 0 and result.kind == Symbol:
    dec fuel
    let decl = findTypeDecl(defs, result.symId)
    if not decl.hasMore:
      missing.add result.symId
      break
    let body = asTypeDecl(decl).body
    if body.typeKind != DistinctT: break
    result = firstChild(body)
    if not recursive: break

proc genericHead(defs, arg: NifCursor; o: var NifBuilder): bool =
  ## A generic instance's declaration carries `(at <head> <args>…)` in its
  ## typevars slot — the uninstantiated symbol and the arguments it was
  ## instantiated with. That is exactly `genericHead` plus `genericParams`.
  ## Emits nothing and returns false when `arg` is not a generic instance.
  result = false
  if arg.kind != Symbol: return
  let decl = findTypeDecl(defs, arg.symId)
  if not decl.hasMore: return
  let typevars = asTypeDecl(decl).typevars
  if typevars.typeKind != AtT: return
  o.addSubtree firstChild(typevars)
  result = true

proc isNamedTuple(defs, arg: NifCursor; missing: var seq[SymId]): bool =
  ## Follows aliases and generic instances to the tuple they stand for. The
  ## fields of a named tuple are `(kv name type)`, those of an unnamed one types.
  result = false
  var t = arg
  var fuel = 100
  while fuel > 0 and t.kind == Symbol:
    dec fuel
    let decl = findTypeDecl(defs, t.symId)
    if not decl.hasMore:
      missing.add t.symId
      return
    t = asTypeDecl(decl).body
  if t.typeKind == TupleT:
    let field = firstChild(t)
    result = field.hasMore and field.otherKind == KvU

proc tr(n: NifCursor; defs: NifCursor): NifBuilder =
  let trait = pluginName(n)
  var arg = unwrap(callArgs(n))

  # First round on a nominal argument: nothing has been provided yet, so ask.
  var missing: seq[SymId] = @[]
  collectUnknown(defs, arg, missing, instanceArgs = false)
  if missing.len > 0:
    return needTypes(missing)

  if arg.kind == Symbol and isTypevar(defs, arg.symId):
    # Nothing here can be decided from a type variable: whether `T` is
    # `distinct`, or a generic instance, is a property of what it is bound to.
    # Ask again after instantiation.
    return deferExpansion()

  case trait
  of "distinctBase", "distinctBaseShallow":
    var wanted: seq[SymId] = @[]
    let base = distinctBase(defs, arg, trait == "distinctBase", wanted)
    if wanted.len > 0:
      # A deeper `distinct` layer named a symbol we have not been given yet.
      return needTypes(wanted)
    result = createTree()
    result.addSubtree base
  of "genericHead", "stripGenericParams":
    result = createTree()
    if not genericHead(defs, arg, result):
      if trait == "stripGenericParams":
        result.addSubtree arg
      else:
        result = errorTree("'genericHead' expects an instantiated generic type", n)
  of "isNamedTuple":
    var wanted: seq[SymId] = @[]
    let named = isNamedTuple(defs, arg, wanted)
    if wanted.len > 0:
      return needTypes(wanted)
    result = createTree()
    result.withTree (if named: TrueX else: FalseX), n.info:
      discard
  of "name", "$":
    # Rendering needs the declarations of a generic instance's arguments too.
    var wanted: seq[SymId] = @[]
    collectUnknown(defs, arg, wanted, instanceArgs = true)
    if wanted.len > 0:
      return needTypes(wanted)
    var ty = arg
    let s = renderTypeName(defs, ty)
    result = createTree()
    result.addStrLit s
  else:
    result = errorTree("unknown type trait: '" & trait & "'", n)

var inp = loadPluginInput()
var defs = loadTypeDefinitions()
saveTree tr(inp, defs)
