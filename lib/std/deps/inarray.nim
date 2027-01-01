## The plugin behind `contains(array, x)` in `system`: turns `x in [a, b, c]`
## into `x == a or x == b or x == c`, which needs no array.

import plugins

proc isSimple(n: NifCursor): bool =
  ## A literal, a variable or a field of one: evaluating `n` late, repeatedly
  ## or not at all makes no difference.
  if n.kind == TagLit:
    result = n.exprKind in {SufX, TrueX, FalseX, NilX} or
      (n.exprKind in {DotX, DdotX, DerefX, HderefX} and isSimple(firstChild(n)))
  else:
    result = n.kind in {Symbol, IntLit, UIntLit, FloatLit, CharLit, StrLit}

proc addEq(dest: var NifBuilder; x, elem: NifCursor) =
  dest.withTree InfixX, x.info:
    dest.addIdent "=="
    dest.addSubtree x
    dest.addSubtree elem

proc addOrs(dest: var NifBuilder; x: NifCursor; elems: seq[NifCursor]; i: int) =
  if i < elems.len - 1:
    dest.withTree InfixX, x.info:
      dest.addIdent "or"
      addEq dest, x, elems[i]
      addOrs dest, x, elems, i + 1
  else:
    addEq dest, x, elems[i]

proc transform(n: NifCursor): NifBuilder =
  let info = n.info
  let arr = callArgs(n)
  var x = arr
  skip x

  var elems: seq[NifCursor] = @[]
  if arr.exprKind == AconstrX and isSimple(x):
    var e = firstChild(arr)
    skip e # type
    while e.hasMore:
      if not isSimple(e):
        elems.setLen 0
        break
      elems.add e
      skip e

  result = createTree()
  if elems.len == 0:
    result.withTree CallX, info:
      result.addIdent "contains"
      result.withTree CallX, info:
        result.addIdent "toOpenArray"
        result.addSubtree arr
      result.addSubtree x
  else:
    addOrs result, x, elems, 0

var input = loadPluginInput()
saveTree transform(input)
