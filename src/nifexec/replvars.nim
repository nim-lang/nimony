#
#           nifexec — the names and types of a REPL
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## A variable or a type that is declared again must not share its name with the one
## before: values of both exist while one is turned into the other. So the module has
## `x_repl1` and `Node_repl1`, and `x` and `Node` are aliases of the newest version.
##
## The type of `var x = e` is what the compiler found out, read from the `.s.nif` file.
## `typeof(e)` would change its meaning together with the names in `e`.

import std / [strutils, tables, sets]
import nifreader, stringviews

const Mark = "_repl"

proc versioned*(name: string; version: int): string =
  ## 0: the name is used as it is.
  if version == 0: name else: name & Mark & $version

proc plain*(s: string): string =
  ## Without the versions: for what the user gets to see.
  result = ""
  var i = 0
  while i < s.len:
    if s.continuesWith(Mark, i) and i + Mark.len < s.len and s[i + Mark.len] in Digits:
      i += Mark.len
      while i < s.len and s[i] in Digits: inc i
    else:
      result.add s[i]
      inc i

proc literalEnd*(s: string; i: int): int =
  ## Behind the string, the character or the comment that starts at `i`; `i` if none does.
  result = i
  case s[i]
  of '"':
    let long = s.continuesWith("\"\"\"", i)
    let raw = long or i > 0 and s[i-1] in IdentChars
    result += (if long: 3 else: 1)
    while result < s.len and not (if long: s.continuesWith("\"\"\"", result) else: s[result] == '"'):
      if s[result] == '\\' and not raw: inc result
      inc result
    result += (if long: 3 else: 1)
  of '\'':
    # the quote of `3'u8` is not the start of one
    if i == 0 or s[i-1] notin IdentChars:
      inc result
      if result < s.len and s[result] == '\\': inc result
      while result < s.len and s[result] != '\'': inc result
      inc result
  of '#':
    while result < s.len and s[result] != '\n': inc result
  else: discard
  result = min(result, s.len)

iterator uses(s: string): (int, int) =
  ## The names in `s`, without those of fields and named arguments.
  var i = 0
  var depth = 0
  while i < s.len:
    let e = literalEnd(s, i)
    if e > i: i = e
    elif s[i] in IdentStartChars:
      let first = i
      while i < s.len and s[i] in IdentChars: inc i
      var next = i
      while next < s.len and s[next] == ' ': inc next
      let isField = first > 0 and s[first-1] == '.' and (first < 2 or s[first-2] != '.')
      let isLabel = next < s.len and (s[next] == ':' or s[next] == '=' and depth > 0) and
                    (next + 1 >= s.len or s[next+1] notin {'=', ':'})
      if not isField and not isLabel: yield (first, i)
    elif s[i] in Digits:
      while i < s.len and s[i] in IdentChars: inc i
    else:
      if s[i] in {'(', '[', '{'}: inc depth
      elif s[i] in {')', ']', '}'}: dec depth
      inc i

proc mentions*(s, name: string): bool =
  result = false
  for (a, b) in uses(s):
    if s.substr(a, b - 1) == name: return true

proc renamed*(s: string; names: Table[string, string]): string =
  result = ""
  var last = 0
  for (a, b) in uses(s):
    let name = s.substr(a, b - 1)
    if names.hasKey(name):
      result.add s.substr(last, a - 1)
      result.add names.getOrDefault(name)
      last = b
  result.add s.substr(last)

proc withCalls*(s: string; vars: HashSet[string]): string =
  ## `(f)(x)` for `f(x)` if `f` is a variable: its name is a template without parameters,
  ## which cannot be called with one. It means the same if `f` is a local there.
  result = ""
  var last = 0
  var before = ""             # the name before, to know a declaration
  for (a, b) in uses(s):
    let name = s.substr(a, b - 1)
    if b < s.len and s[b] == '(' and name in vars and
        before notin ["proc", "func", "iterator", "template", "macro", "converter", "method"]:
      result.add s.substr(last, a - 1) & "(" & name & ")"
      last = b
    before = name
  result.add s.substr(last)

type
  TypeKind* = enum
    OtherType, ObjectType, RefType, FixedType, BaseType
      ## `FixedType`: an enum or a concept, `BaseType`: an object other types can inherit from, or one that inherits.
      ## What a `ref` to it leads to is not known.
  TypeDecl* = object
    name*, params*: string    ## `params`: "" or `[T]`
    version*: int             ## 0 for an enum, whose values would exist twice, and a concept
    text*: string             ## the declaration, with versioned names

proc kind*(t: TypeDecl): TypeKind =
  let s = t.text.substr(t.text.find('=') + 1).splitWhitespace
  if s.len == 0: return OtherType
  let first = if s[0] == "ref" and s.len > 1: 1 else: 0
  if s[first] == "object":
    if s.len > first + 1 and s[first + 1] == "of" or "RootObj" in s: BaseType
    elif first == 1: RefType
    else: ObjectType
  elif s[0] in ["enum", "concept"]: FixedType
  elif s[0] == "tuple" or s[0].startsWith("tuple["): ObjectType
  else: OtherType

proc alias*(t: TypeDecl): string =
  var args = ""
  if t.params.len > 0:
    for p in t.params[1 .. ^2].split({',', ';'}):
      if args.len > 0: args.add ", "
      args.add p.split(':')[0].strip
    args = "[" & args & "]"
  if t.version == 0: return ""
  result = t.name & t.params & " = " & versioned(t.name, t.version) & args

# --------------------- what the compiler knows about the types ----------------

type
  Tree = ref object
    kind: NifKind
    s: string                 # the tag, the symbol or the literal
    kids: seq[Tree]

proc parse(r: var Reader; t: ExpandedToken): Tree =
  result = Tree(kind: t.tk)
  case t.tk
  of ParLe:
    result.s = $t.data
    while true:
      var k = default(ExpandedToken)
      next r, k
      if k.tk in {ParRi, EofToken}: break
      result.kids.add parse(r, k)
  of Symbol, SymbolDef, Ident, StringLit: result.s = r.decodeStr(t)
  of DotToken: discard
  else: result.s = $t.data

type
  Types = object
    modules: HashSet[string]            ## whose names the module can use
    instances: Table[string, Tree]      ## the `(at …)` of an instantiated type
    globals: Table[string, Tree]

proc collect(t: Tree; res: var Types) =
  if t.kind != ParLe: return
  if t.s == "import":
    for k in t.kids:
      if k.s == "kv" and k.kids.len > 0: res.modules.incl k.kids[0].s
  elif t.s == "type" and t.kids.len > 2 and t.kids[2].s == "at": res.instances[t.kids[0].s] = t.kids[2]
  elif t.s == "gvar" and t.kids.len > 3: res.globals[t.kids[0].s.split('.')[0]] = t.kids[3]
  elif t.s == "stmts":
    for k in t.kids: collect k, res

proc show(t: Tree; types: Types): string =
  ## As Nim source, "" if there is none.
  template sub(i: int): string = show(t.kids[i], types)
  result = ""
  if t.kind == Symbol:
    if types.instances.hasKey(t.s): return show(types.instances.getOrDefault(t.s), types)
    let parts = t.s.split('.')
    if parts.len == 3 and parts[2] in types.modules: result = parts[0]
    return
  if t.kind != ParLe: return
  case t.s
  of "i", "u", "f":
    let default = t.kids[0].s in ["64", "-1"]
    result = (case t.s
              of "i": "int"
              of "u": "uint"
              else: "float") & (if default: "" else: t.kids[0].s)
  of "c": result = "char"
  of "bool", "cstring", "pointer": result = t.s
  of "ref", "ptr":
    var isNil = false
    for k in t.kids: isNil = isNil or k.s == "nil"
    let parts = t.kids[0].s.split('.')
    if t.kids[0].kind == Symbol and parts.len == 4 and parts[1] == "Obj":
      # `type T = ref object`: only `T` has a name
      if t.s == "ref" and parts[3] in types.modules: result = parts[0]
    else:
      let base = sub(0)
      if base.len > 0: result = t.s & " " & base
    if isNil and result.len > 0: result = "nil " & result
  of "set":
    if sub(0).len > 0: result = "set[" & sub(0) & "]"
  of "rangetype":
    if t.kids.len == 3 and t.kids[1].kind == IntLit and t.kids[2].kind == IntLit:
      result = "range[" & t.kids[1].s & ".." & t.kids[2].s & "]"
  of "array":
    var index = sub(1)
    if index.startsWith("range["): index = index[6 .. ^2]
    if index.len > 0 and sub(0).len > 0: result = "array[" & index & ", " & sub(0) & "]"
  of "tuple", "at":
    let named = t.s == "tuple" and t.kids.len > 0 and t.kids[0].s == "kv"
    let first = if t.s == "at": 1 else: 0
    for i in first ..< t.kids.len:
      if i > first: result.add ", "
      let k = if named: show(t.kids[i].kids[1], types) else: sub(i)
      if k.len == 0: return ""
      if named: result.add t.kids[i].kids[0].s & ": "
      result.add k
    if t.s == "at":
      let generic = sub(0)
      result = if generic.len > 0: generic & "[" & result & "]" else: ""
    elif named: result = "tuple[" & result & "]"
    elif t.kids.len == 1: result = "(" & result & ",)"
    else: result = "(" & result & ")"
  else: discard

proc variableTypes*(nif, module: string): Table[string, string] =
  ## Of each global in a checked module: its type, "" if that cannot be written down there.
  result = initTable[string, string]()
  var types = Types()
  types.modules.incl module
  var r = open(nif)
  discard processDirectives(r)
  while true:
    var t = default(ExpandedToken)
    next r, t
    if t.tk == EofToken: break
    if t.tk == ParLe: collect parse(r, t), types
  close r
  for name, t in types.globals: result[name] = show(t, types)

# --------------------- old values, new types ----------------------------------

# `b` is zeroed memory. A field that is new stays so, even one of a type without a nil:
# the same as for a global that gets a new field by a reload.
const
  Seen = "seen: var Table[int, int]"
  Containers = """
proc replPut[S, T](x: S; y: var T; $1) {.untyped.} =
  when S is T: y = x
  else: replMove x, y, seen
proc replMove(a: int; b: var float; $1) = b = float(a)
proc replMove[S, T](a: seq[S]; b: var seq[T]; $1) {.untyped.} =
  b = @[]
  for x in a:
    var y {.noinit.}: T
    zeroMem addr y, sizeof(T)
    replPut x, y, seen
    b.add y
proc replMove[N, S, T](a: array[N, S]; b: var array[N, T]; $1) {.untyped.} =
  for i in low(a) .. high(a): replPut a[i], b[i], seen
proc replMove[K, S, T](a: Table[K, S]; b: var Table[K, T]; $1) {.untyped.} =
  b = initTable[K, T]()
  for k, x in pairs(a):
    var y {.noinit.}: T
    zeroMem addr y, sizeof(T)
    replPut x, y, seen
    b[k] = y
proc replMove[A, B, S, T](a: (A, B); b: var (S, T); $1) {.untyped.} =
  replPut a[0], b[0], seen
  replPut a[1], b[1], seen
"""
  OfObject = """
proc replMove(a: $2; b: var $3; $1) =
  for n, y in fieldPairs(b):
    for m, x in fieldPairs(a):
      when n == m: replPut x, y, seen
"""
  OfEnum = """
proc replMove(a: $2; b: var $3; $1) =
  b = default($3)
  for y in low($3) .. high($3):
    if $$y == $$a:
      b = y
      return
  echo "note: there is no `", a, "` any more, it became `", b, "`"
"""
  # Shared and circular references stay so: `seen` knows what an old one became.
  # The `cast`s are between a reference and its address as the key of that table.
  OfRef = """
proc replMove(a: nil $2; b: var (nil $3); $1) =
  if a == nil: b = nil
  else:
    let at = cast[int](a)
    if seen.hasKey(at): b = cast[$3](seen.getOrQuit(at))
    else:
      var c {.noinit.}: $3
      zeroMem addr c, sizeof($3)
      new c
      b = c
      seen[at] = cast[int](c)
      for n, y in fieldPairs(c[]):
        for m, x in fieldPairs(a[]):
          when n == m: replPut x, y, seen
"""

proc moveProcs*(changed: seq[(TypeDecl, TypeDecl)]): string =
  ## `replMove` for the values of the changed types and of the containers they are in.
  var heads = ""
  var bodies = ""
  for (old, new) in changed:
    let k = kind(new)
    if kind(old) == k and new.params.len == 0 and k in {ObjectType, RefType}:
      let body = (if k == RefType: OfRef else: OfObject) % [Seen, versioned(old.name, old.version), versioned(new.name, new.version)]
      heads.add body.strip.splitLines[0].strip(chars = {' ', '='}) & "\n"
      bodies.add body
  result = heads & Containers % [Seen] & bodies
