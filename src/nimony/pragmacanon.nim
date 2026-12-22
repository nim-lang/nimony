import std / [sets]
include ".." / lib / nifprelude
import nimony_model, decls

type
  CheckedPragmas* = object
    pragmas: set[NimonyPragma]
    callconv: CallConv = NoCallConv
    idents: HashSet[StrId]  # raw names without a template symbol
    custom: HashSet[SymId]  # resolved custom pragma templates

proc preservedPragmaSym*(n: Cursor): SymId =
  ## An attachment `(pragma <sym> ...)` names its template, unlike the bare
  ## `(pragma)` marker that declares a custom pragma.
  if n.isTagLit and n.pragmaKind == PragmaP:
    let arg = n.sub
    if arg.isSymbol:
      return arg.symId
  result = NoSymId

proc isCustomChecked*(c: var CheckedPragmas; sym: SymId): bool =
  result = c.custom.containsOrIncl(sym)

proc isNameChecked*(c: var CheckedPragmas; name: StrId; sym = NoSymId): bool =
  ## A raw annotation (e.g. from `push`) must share the key of its preserved
  ## form. Only fall back to the spelling when there is no template symbol.
  if sym != NoSymId:
    result = c.isCustomChecked(sym)
  else:
    result = name != StrId(0) and c.idents.containsOrIncl(name)

proc isChecked*(c: var CheckedPragmas; n: Cursor; kind: SymKind): bool =
  ## Raw custom pragmas are checked by `semPragma` after name resolution.
  result = false
  if not kind.isRoutine and callConvKind(n) != NoCallConv:
    result = true
  else:
    var n2 = n
    if n2.substructureKind == KvU or n2.exprKind == CallX:
      inc n2
    if (let pk = pragmaKind(n2); pk != NoPragma):
      if pk == CallConvP:
        # callConv: X is a calling convention wrapper, treat like a calling convention
        if not kind.isRoutine:
          result = true
        else:
          result = c.callconv != NoCallConv
          if not result:
            # peek at the value to get the actual calling convention
            var n3 = n2
            inc n3
            let cc = callConvKind(n3)
            if cc != NoCallConv:
              c.callconv = cc
      elif pk == PragmaP and (let sym = preservedPragmaSym(n2); sym != NoSymId):
        result = c.isCustomChecked(sym)
      else:
        result = pk in c.pragmas
        if not result:
          c.pragmas.incl pk
    elif kind.isRoutine and (let cc = callConvKind(n2); cc != NoCallConv):
      result = c.callconv != NoCallConv
      if not result:
        c.callconv = cc
