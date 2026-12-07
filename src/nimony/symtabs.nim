#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

when defined(nimony):
  # `Scope.up` is a nilable chain: the toplevel scope has nothing above it.
  {.feature: "lenientnils".}

import std / [tables, sets]
include ".." / lib / nifprelude
include ".." / lib / compat2
import nimony_model, identstyle

const
  InvalidPos* = -1
  ImportedPos* = -2

type
  Sym* = object
    kind*: SymKind
    name*: SymId
    pos*: int

  ScopeKind* = enum
    NormalScope, ToplevelScope, ImportScope
  Scope* {.acyclic.} = ref object
    tab*: Table[StrId, seq[Sym]] # 'seq' because of overloading
    undo: seq[Table[StrId, int]] # len of 'key' to reset tab[key] to.
    up*: Scope
    kind*: ScopeKind

iterator stylesOfScope*(s: Scope; name: StrId; ignoreStyle: bool): StrId {.sideEffect.} =
  ## Yields every key in `s.tab` that, under the active style mode, should be
  ## considered a match for `name`. When `ignoreStyle` is false this is just
  ## `name`. When `ignoreStyle` is true we walk the global style-group index
  ## (`pool.styleSiblings`) and yield only those siblings that actually live
  ## in this scope.
  if not ignoreStyle:
    yield name
  else:
    for k in styleSiblings(name):
      if s.tab.hasKey(k): yield k

proc suspendShadows*(s: Scope): seq[Table[StrId, int]] =
  ## Declarations made until `resumeShadows` are not undone by a rollback of
  ## a shadow scope that is open on `s` now. Used by `resolveDeferredLocal`
  ## (semdecls.nim), which declares a toplevel local found on demand.
  result = move s.undo

proc resumeShadows*(s: Scope; undo: sink seq[Table[StrId, int]]) =
  s.undo = undo

proc openShadowScope*(s: Scope) =
  s.undo.add initTable[StrId, int]()

proc commitShadowScope*(s: Scope) =
  let last = s.undo.len - 1
  if last > 0:
    # an enclosing shadow scope must still be able to undo what this one kept
    for k, oldLen in uncheckedBorrow(s.undo[last]):
      if not s.undo[last-1].hasKey(k): s.undo[last-1][k] = oldLen
  s.undo.shrink last

proc onlyDeclares*(s: Scope; name: StrId; sym: SymId): bool =
  ## `name` is free in `s` or names `sym` itself (an injected namesake wins).
  result = true
  for x in s.tab.getOrDefault(name):
    if x.name != sym: result = false

proc rollbackShadowScope*(s: Scope; discarded: var HashSet[SymId]) =
  ## `discarded` collects the locals removed, so a later emission can declare them again.
  let last = s.undo.len - 1
  for k, oldLen in uncheckedBorrow(s.undo[last]):
    # `k` was recorded here when we shadowed it, so the entry exists; use
    # `mgetOrPut` rather than `[]` to stay non-raising.
    let syms = addr s.tab.mgetOrPut(k, @[])
    for i in oldLen ..< syms[].len:
      if syms[][i].kind in {LetY, VarY, GletY, GvarY, TletY, TvarY, ConstY}: discarded.incl syms[][i].name
    syms[].shrink oldLen
  s.undo.shrink last

proc remember(s: Scope; name: StrId) {.inline.} =
  let last = s.undo.len - 1
  if last >= 0:
    if not s.undo[last].hasKey(name):
      s.undo[last][name] = s.tab.getOrDefault(name).len

proc rememberZero(s: Scope; name: StrId) {.inline.} =
  let last = s.undo.len - 1
  if last >= 0:
    if not s.undo[last].hasKey(name):
      s.undo[last][name] = 0

proc isUnderscore*(lit: StrId): bool =
  # could speed up by caching id of _
  result = pool.strings[lit] == "_"

proc addOverloadable*(s: Scope; name: StrId; sym: Sym) =
  if not isUnderscore(name):
    s.remember name
    s.tab.mgetOrPut(name, @[]).add sym

proc removeOverloadable*(s: Scope; name: StrId; symId: SymId) =
  ## Remove a symbol from the overload set. Used for forward declaration merging.
  if s.tab.hasKey(name):
    var syms = s.tab.getOrDefault(name)
    for i in countdown(syms.high, 0):
      if syms[i].name == symId:
        # order-preserving delete: shift tail down, then shrink.
        var j = i
        while j < syms.high:
          let tmp = syms[j+1]
          syms[j] = tmp
          inc j
        shrink(syms, syms.len-1)
        break
    s.tab[name] = syms

type
  AddStatus* = enum
    Conflict, Success

proc addNonOverloadable*(s: Scope; name: StrId; sym: Sym): AddStatus =
  if isUnderscore(name):
    return Success
  let existing = s.tab.getOrDefault(name)
  if existing.len == 0:
    # no error
    s.rememberZero name
    s.tab.mgetOrPut(name, @[]).add sym
    result = Success
  else:
    # error: symbol already exists of the same name:
    result = Conflict
