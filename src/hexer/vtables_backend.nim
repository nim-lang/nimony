#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## VTable generation. We need to do:
## - Generate vtables for all classes declared in the module
## - Patch object constructors to setup the vtable pointer
## - Transform calls to virtual methods into calls to the vtable
## - Translate the `of` operator into something NIFC can understand

import std/[assertions, tables, hashes, sets, syncio, strutils]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / tinyhashes
import ".." / lib / [nifindexes, symparser, treemangler]
import passes, closuretypes
import ".." / finalir / finalir_model
import ".." / nimony / [nimony_model, decls, programs, typenav, renderer, builtintypes, typeprops, typekeys, vtables_frontend]
from duplifier import constructsValue
from coro_transform import coroHelperName, publishWrapperSignature

type
  VTableState = enum
    Others
    AlreadyImported
    Mine
  VTable = object
    display: seq[SymId]
    methods: seq[SymId]
    signatureToIndex: Table[string, int]
    parent: SymId
    state: VTableState

  MethodDecl = object
    cls: SymId
    name: SymId
    params: Cursor  # the routine's `(params …)` node
    passive: bool   # `name` is a `.passive` method's `init` wrapper

  Context* = object
    tmpCounter: int
    typeCache: TypeCache
    needsXelim: bool
    moduleSuffix: string
    vtables: Table[SymId, VTable]
    vtableNames: Table[SymId, SymId]
    classes: seq[(SymId, bool)] # (class, declaredInThisModule)
    getRttiSym: SymId
    methodDecls: seq[MethodDecl]

when not defined(nimony):
  proc tr(c: var Context; dest: var TokenBuf; n: var Cursor)

proc computeVTableName(c: var Context; cls: SymId; tag = "vt"): SymId =
  result = pool.symId(
    derivedName(pool.symWithoutModule(cls), tag) & "." & pool.symModule(cls))

proc getVTableName(c: var Context; cls: SymId): SymId =
  if c.vtableNames.hasKey(cls):
    result = c.vtableNames.getOrQuit(cls)
  else:
    result = computeVTableName(c, cls)
    c.vtableNames[cls] = result

proc trProcDecl(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let decl = n
  var r = asRoutine(n)
  c.typeCache.openScope()
  copyInto(dest, n):
    let isConcrete = c.typeCache.takeRoutineHeader(dest, decl, n)
    if isConcrete:
      let symId = r.name.symId
      if isLocalDecl(symId):
        c.typeCache.registerLocal(symId, r.kind, decl)
      tr c, dest, n
    else:
      takeTree dest, n
  c.typeCache.closeScope()

type
  TempLoc = object
    sym: SymId
    needsDeref, needsParRi: bool

proc useTemp(dest: var TokenBuf; temp: TempLoc; info: NifLineInfo) =
  if temp.needsDeref:
    copyIntoKind dest, DerefX, info:
      dest.addSymUse temp.sym, info
  else:
    dest.addSymUse temp.sym, info

proc closeTemp(dest: var TokenBuf; temp: TempLoc) =
  if temp.needsParRi:
    addParRi dest

proc evalOnce(c: var Context; dest: var TokenBuf; n: var Cursor): TempLoc =
  if n.kind == Symbol:
    result = TempLoc(sym: n.symId, needsDeref: false, needsParRi: false)
    inc n
    return result

  let info = n.info
  var takeAddr = not constructsValue(n) and n.exprKind notin {AddrX, HaddrX}
  let argType = skipModifier getType(c.typeCache, n)
  if argType.typeKind in {RefT, PtrT}:
    takeAddr = false
  c.needsXelim = true

  dest.addParLe(ExprX, info) # will be closed with closeTemp
  copyIntoKind dest, StmtsS, info:
    let symId = pool.symId("`vtableTemp." & $c.tmpCounter)
    inc c.tmpCounter

    copyIntoKind dest, VarS, info:
      addSymDef dest, symId, info
      dest.addEmpty2 info # export marker, pragma
      if takeAddr:
        # type:
        copyIntoKind dest, PtrT, info:
          copyTree dest, argType
        # value:
        copyIntoKind dest, AddrX, info:
          tr c, dest, n
      else:
        # type:
        copyTree dest, argType
        # value:
        tr c, dest, n
  result = TempLoc(sym: symId, needsDeref: takeAddr, needsParRi: true)

proc isMethod(c: var Context; s: SymId): bool =
  let res = tryLoadSym(s)
  if res.status == LacksNothing:
    result = res.decl.symKind == MethodY
  else:
    let info = getLocalInfo(c.typeCache, s)
    result = info.kind == MethodY

proc isPassiveMethod(fn: SymId): bool =
  let res = tryLoadSym(fn)
  result = res.status == LacksNothing and
    res.decl.symKind in {MethodY, ProcY} and
    hasPragma(asRoutine(res.decl).pragmas, PassiveP)

proc slotTarget(fn: SymId): SymId =
  ## What a vtable slot holds for the method `fn`. After `cps` a `.passive`
  ## method is two routines: the state proc, which kept the method's name but
  ## takes the frame as well, and its `init` wrapper, which takes the
  ## method's own arguments plus the caller's continuation. Dispatch has to
  ## reach the wrapper — every passive call site is lowered to call it — so
  ## that is what the slot holds, in every module that builds this vtable.
  ## The slot's key stays the method's frontend key, the one sem writes into
  ## the class's `(methods)` pragma, so a foreign module that only sees the
  ## pragma arrives at the same slot. A foreign wrapper is published here so
  ## the vtable constant can name it.
  if isPassiveMethod(fn):
    publishWrapperSignature(fn, "")
    result = coroHelperName(fn, "init", "")
  else:
    result = fn

proc loadVTable(c: var Context; cls: SymId) =
  # Interface files only store the "diff" of the vtable so we need to
  # compute it properly here.
  var parent = SymId(0)
  for inh in inheritanceChain(cls):
    if parent == SymId(0): parent = inh
    if inh notin c.vtables:
      loadVTable c, inh

  # now apply the diff:
  let diff = vtables_frontend.loadVTable(cls)
  var dest = VTable(display: @[], methods: @[], state: Others)
  if parent != SymId(0):
    let parentVT = addr c.vtables.getOrQuit(parent)
    dest.methods = parentVT[].methods
    dest.signatureToIndex = parentVT[].signatureToIndex

  for entry in diff:
    let sig = pool.strings[entry.signature]
    let fn = slotTarget(entry.fn)
    let idx = dest.signatureToIndex.getOrDefault(sig, -1)
    if idx == -1:
      dest.methods.add fn
      dest.signatureToIndex[sig] = dest.methods.len - 1
    else:
      dest.methods[idx] = fn

  c.vtables[cls] = ensureMove dest

proc getMethodIndex(c: var Context; cls, fn: SymId): int =
  if not c.vtables.hasKey(cls):
    c.loadVTable(cls)

  result = c.vtables.getOrQuit(cls).methods.find(fn)
  if result == -1:
    error "method `" & pool.symString(fn) & "` not found in class " & pool.symString(cls)

proc isLocalVar(c: var Context; n: Cursor): bool {.inline.} =
  n.kind == Symbol and getLocalInfo(c.typeCache, n.symId).kind in {VarY, LetY, ResultY, GvarY, GletY, TvarY, TletY}

proc genProctype(c: var Context; dest: var TokenBuf; typ: Cursor) =
  var n = typ
  dest.copyIntoKind ProctypeT, NoLineInfo:
    dest.addDotToken() # nilability tag
    # params and return type, a `.closure` proctype in them as the (fn, env)
    # tuple the arguments are (#333):
    for _ in 1..2:
      dest.add loweredClosureType(n)
      skip n
    # calling convention is always nimcall for now:
    dest.copyIntoKind PragmasU, NoLineInfo:
      dest.addParPair Nimcall, NoLineInfo
      # A `.raises` method returns its error code at the Leng level, and the
      # slot is called through this type: without the pragma the cast says
      # `void` while every implementation returns the code (#raises-method).
      if n.substructureKind == PragmasU:
        var p = n
        p.into:
          while p.hasMore:
            if p.pragmaKind == RaisesP: dest.addSubtree p
            skip p

type ClassInfo = object
  root: SymId
  level: int
  ptrKind: TypeKind

proc genVtableField(c: var Context; dest: var TokenBuf; x: Cursor; class: ClassInfo; info: NifLineInfo)

proc trMethodCall(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let fnNode = n.load()
  var fnType = getType(c.typeCache, n)
  assert fnType.typeKind != AutoT
  let fn = n.symId
  inc n # skip fn
  let typ = skipModifier getType(c.typeCache, n)
  # We assume "object slicing" here:
  let canUseStaticCall = (typ.typeKind notin {RefT, PtrT} and isLocalVar(c, n)) or typ.isFinal
  let cls = getClass(typ)
  if cls == SymId(0):
    dest.add fnNode
    error "cannot call method `" & pool.symString(fn) & "` on type " & typeToString(typ)
  elif canUseStaticCall:
    dest.add fnNode
  else:
    let info = n.info
    var temp = evalOnce(c, dest, n)

    if fnType.typeKind in RoutineTypes:
      skipToParams fnType

    var paramList = fnType
    assert paramList.substructureKind == ParamsU
    inc paramList
    let param = takeLocal(paramList, SkipFinalParRi)
    if param.typ.skipModifier.typeKind in {RefT, PtrT}:
      # nil check
      if not temp.needsParRi:
        c.needsXelim = true
        dest.addParLe(ExprX, info)
        temp.needsParRi = true
      copyIntoKind dest, CallS, info:
        dest.addSymUse(pool.symId("nimChckNilDisp.0." & SystemModuleSuffix), info)
        useTemp dest, temp, info
    copyIntoKind dest, CastX, info:
      genProctype(c, dest, fnType)
      copyIntoKind dest, PatX, info:
        copyIntoKind dest, DotX, info:
          copyIntoKind dest, DerefX, info:
            var tempUseBuf = createTokenBuf(4)
            useTemp tempUseBuf, temp, info
            var root = SymId(0)
            var level = 0
            for parent in inheritanceChain(cls):
              root = parent
              inc level
            genVtableField c, dest, beginRead(tempUseBuf), ClassInfo(root: root, level: level, ptrKind: typ.typeKind), info
          dest.addSymUse pool.symId(MethodsField), info
          dest.addIntLit 0, info # this is getting stupid...
        let idx = getMethodIndex(c, cls, fn)
        dest.addIntLit idx, info
    closeTemp dest, temp
    # first arg still need to be passed to the method:
    useTemp dest, temp, info
  # other arguments are handled by the regular code:
  while n.hasMore:
    tr c, dest, n

proc maybeImport(c: var Context; cls, vtabName: SymId) =
  if not c.vtables.hasKey(cls):
    c.loadVTable(cls)

  let vt = addr c.vtables.getOrQuit(cls)
  let state = vt[].state
  if state == Others:
    vt[].state = AlreadyImported
    var decl = createTokenBuf(8)
    decl.copyIntoKind ConstS, NoLineInfo:
      decl.addSymDef vtabName, NoLineInfo
      decl.addIdent("x", NoLineInfo) # exported
      decl.addEmpty() # pragmas
      decl.addSymUse pool.symId("Rtti.0." & SystemModuleSuffix), NoLineInfo
      decl.addEmpty() # value
    programs.publish vtabName, decl

proc trGetRtti(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  n.into: # call
    skip n # skip "getRtti" symbol
    assert n.kind == Symbol # we have the class name here
    let typ = getType(c.typeCache, n)
    let cls = getClass(typ)
    let vtabName = getVTableName(c, cls)
    dest.copyIntoKind AddrX, info:
      dest.addSymUse vtabName, info
      maybeImport(c, cls, vtabName)
    inc n

proc trObjConstr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  takeInto dest, n: # objconstr
    var cls = SymId(0)
    if n.kind == Symbol and hasRtti(n.symId):
      cls = n.symId

    dest.takeTree n # type
    if cls != SymId(0):
      #dest.copyIntoKind KvU, info:
      #  dest.copyIntoSymUse pool.symId(VTableField), info
      let vtabName = getVTableName(c, cls)
      dest.copyIntoKind AddrX, info:
        dest.addSymUse vtabName, info
      maybeImport(c, cls, vtabName)
    while n.hasMore:
      tr c, dest, n

proc trCall(c: var Context; dest: var TokenBuf; n: var Cursor; forceStaticCall: bool) =
  let fn = n.childCursor
  if not forceStaticCall and fn.kind == Symbol and isMethod(c, fn.symId):
    takeInto dest, n: # `(call)`
      trMethodCall c, dest, n
  elif fn.kind == Symbol and fn.symId == c.getRttiSym:
    trGetRtti c, dest, n
  else:
    takeInto dest, n: # `(call)`
      while n.hasMore:
        tr c, dest, n

proc trProcCall(c: var Context; dest: var TokenBuf; n: var Cursor) =
  # (proccall fn args...) - static call, convert to regular call bypassing vtable
  let info = n.info
  dest.addParLe(CallS, info)
  n.into:  # skip (proccall
    while n.hasMore:
      tr c, dest, n
    dest.addParRi(n.endInfo)

proc classSym(typ: Cursor): SymId =
  ## The type operand of `of` reaches us in two different spellings: as the
  ## expanded type (`(ref A.Obj.0. (notnil))`, produced when the expression is
  ## re-semchecked, e.g. inside a template) or as the bare type symbol `A.0.`
  ## (produced by the direct `of` magic call, whose argument is a `typedesc`
  ## *expression*). `A.0.` is an alias for `(ref A.Obj.0.)`, not the object
  ## type itself, so it has to be followed to `A.Obj.0.` before it can be
  ## hashed or walked up the inheritance chain.
  result = SymId(0)
  var n = typ
  var counter = 20
  while counter > 0:
    dec counter
    if n.typeKind in {RefT, PtrT}:
      inc n
    elif n.kind == Symbol:
      let s = n.symId
      result = s
      let res = tryLoadSym(s)
      if res.status != LacksNothing or res.decl.symKind != TypeY:
        break
      let body = asTypeDecl(res.decl).body
      # a nominal type is the class itself; anything else is an alias to follow
      if isNominal(body.typeKind):
        break
      n = body
    else:
      break

proc classData(typ: Cursor): (int, UHash) =
  result = (0, UHash(0))
  let s = classSym(typ)
  if s != SymId(0):
    for _ in inheritanceChain(s): inc result[0]
    result[1] = uhash(pool.symString(s))

proc genBaseobj(c: var Context; dest: var TokenBuf; x: var Cursor; class: ClassInfo; info: NifLineInfo) =
  if class.ptrKind != NoType:
    # cast is enough, see trBaseobj
    copyIntoKind dest, CastX, info:
      copyIntoKind dest, class.ptrKind, info:
        dest.addSymUse class.root, info
      tr c, dest, x
  else:
    copyIntoKind dest, BaseobjX, info:
      dest.addSymUse class.root, info
      dest.addIntLit(class.level, info)
      tr c, dest, x

proc genVtableField(c: var Context; dest: var TokenBuf; x: Cursor; class: ClassInfo; info: NifLineInfo) =
  # get vtable field of `x`, might need to get to root object
  copyIntoKind dest, DotX, info:
    var x = x
    if class.ptrKind == RefT:
      # past duplifier, so need to do the deref transform here.
      # Do not cast the outer IAref wrapper to the base IAref type: the two
      # IAref structs can have different d.00 offsets on 32-bit ARM when the
      # derived object has int64/float64 fields that require 8-byte alignment,
      # introducing padding between r.00 and d.00 that the base IAref lacks.
      # Instead, deref the original pointer, access d.00, then use BaseobjX
      # to navigate up the inheritance chain via safe .Q field access.
      let dataField = pool.symId(DataField)
      if class.level == 0:
        copyIntoKind dest, DotX, info:
          copyIntoKind dest, DerefX, info:
            tr c, dest, x
          dest.addSymUse(dataField, info)
          dest.addIntLit(0, info)
      else:
        copyIntoKind dest, BaseobjX, info:
          dest.addSymUse(class.root, info)
          dest.addIntLit(class.level, info)
          copyIntoKind dest, DotX, info:
            copyIntoKind dest, DerefX, info:
              tr c, dest, x
            dest.addSymUse(dataField, info)
            dest.addIntLit(0, info)
    elif class.ptrKind == PtrT:
      dest.addParLe(DerefX, info)
      if class.level == 0:
        tr c, dest, x
      else:
        genBaseobj c, dest, x, class, info
      dest.addParRi()
    else:
      if class.level == 0:
        tr c, dest, x
      else:
        genBaseobj c, dest, x, class, info

    dest.copyIntoSymUse pool.symId(VTableField), info
    dest.addIntLit 0, info

proc trInstanceofImpl(c: var Context; dest: var TokenBuf; x, typ: Cursor; info: NifLineInfo) =
  # `v of T` is translated into a logical 'and' expression:
  # let vtab = v.vtab
  # (level < len(vtab.display)) and (vtab.display[level] == hash(T))
  let vtabTempSym = pool.symId("`vtableTemp." & $c.tmpCounter)
  inc c.tmpCounter

  var xt = skipModifier getType(c.typeCache, x)
  let xk = xt.typeKind
  if xk in {RefT, PtrT}:
    inc xt
  var xRoot = SymId(0)
  var xLevel = 0
  if xt.kind == Symbol:
    for parent in inheritanceChain(xt.symId):
      xRoot = parent
      inc xLevel

  c.needsXelim = true
  var x2 = x
  let xTemp = evalOnce(c, dest, x2)
  if xk in {RefT, PtrT}:
    # nil check, always false in old compiler <- that is not true!
    # `x == nil or <the check below>`
    dest.addParLe(OrX, info)
    copyIntoKind dest, EqX, info:
      dest.addParPair(PointerT, info)
      copyIntoKind dest, CastX, info:
        dest.addParPair(PointerT, info)
        useTemp dest, xTemp, info
      dest.addParPair(NilX, info)
  copyIntoKind dest, ExprX, info:
    copyIntoKind dest, StmtsS, info:
      copyIntoKind dest, VarS, info:
        dest.addSymDef vtabTempSym, info
        dest.addEmpty2 info # export marker, pragma
        dest.copyIntoKind PtrT, info:
          dest.addSymUse pool.symId("Rtti.0." & SystemModuleSuffix), info

        var tempUseBuf = createTokenBuf(4)
        useTemp tempUseBuf, xTemp, info
        genVtableField c, dest, beginRead(tempUseBuf), ClassInfo(root: xRoot, level: xLevel, ptrKind: xk), info

      # Get the class data (level and hash)
      let (level, h) = classData(typ)

    # Create the AndX expression for the range check and hash comparison
    copyIntoKind dest, AndX, info:
      # First expression: level < len(vtab.display)
      copyIntoKind dest, LtX, info:
        copyIntoKind dest, IT, info:
          dest.addIntLit -1, info

        dest.addIntLit level, info
        copyIntoKind dest, DotX, info:
          copyIntoKind dest, DerefX, info:
            dest.addSymUse vtabTempSym, info
          dest.copyIntoSymUse pool.symId(DisplayLenField), info
          dest.addIntLit 0, info

      # Second expression: vtab.display[level] == hash(T)
      copyIntoKind dest, EqX, info:
        copyIntoKind dest, UT, info:
          dest.addIntLit 32, info

        copyIntoKind dest, PatX, info:
          copyIntoKind dest, DotX, info:
            copyIntoKind dest, DerefX, info:
              dest.addSymUse vtabTempSym, info
            dest.copyIntoSymUse pool.symId(DisplayField), info
            dest.addIntLit 0, info
          dest.addIntLit level, info

        dest.addUIntLit h, info
  if xk in {RefT, PtrT}:
    # close nil check
    dest.addParRi()
  closeTemp dest, xTemp

proc trInstanceof(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  var x = default(Cursor)
  var typ = default(Cursor)
  n.into: # instanceof
    x = n
    skip n
    typ = n
    skip n # skip type
  trInstanceofImpl c, dest, x, typ, info

type
  MaybeTempKind = enum
    UsesSelf
    UsesTempVal
    UsesTempPtr
  MaybeTemp = object
    kind: MaybeTempKind
    sym: SymId

proc needsTemp(c: var Context; n: Cursor): MaybeTemp =
  if n.kind == Symbol:
    result = MaybeTemp(kind: UsesSelf, sym: n.symId)
  else:
    let symId = pool.symId("`vtableTemp." & $c.tmpCounter)
    inc c.tmpCounter
    let kind = if constructsValue(n): UsesTempVal else: UsesTempPtr
    result = MaybeTemp(kind: kind, sym: symId)

proc trBaseobj(c: var Context; dest: var TokenBuf; nn: var Cursor) =
  let info = nn.info
  var n = nn
  let objStart = n # skip `baseobj`
  n = sub(n)
  let typ = n
  skip n # skip type
  if n.kind == IntLit and n.intVal < 0:
    inc n # integer literal
    let x = n
    skip n # skip expression
    c.needsXelim = true
    copyIntoKind dest, ExprX, info:
      copyIntoKind dest, StmtsS, info:
        let tmp = needsTemp(c, x)
        case tmp.kind
        of UsesSelf:
          discard "nothing to do"
        of UsesTempVal:
          let xt = skipModifier getType(c.typeCache, x)
          copyIntoKind dest, VarS, info:
            dest.addSymDef tmp.sym, info
            dest.addEmpty2 info # export marker, pragma
            dest.addSubtree xt
            var x = x
            tr c, dest, x
          # register so trInstanceofImpl's getType on the temp resolves
          c.typeCache.registerLocal(tmp.sym, VarY, xt)
        of UsesTempPtr:
          let xt = skipModifier getType(c.typeCache, x)
          copyIntoKind dest, VarS, info:
            dest.addSymDef tmp.sym, info
            dest.addEmpty2 info # export marker, pragma
            copyIntoKind dest, PtrT, info:
              dest.addSubtree xt
            copyIntoKind dest, AddrX, info:
              var x = x
              tr c, dest, x
          # register so trInstanceofImpl's getType on the (deref'd) temp resolves
          c.typeCache.registerLocalPtrOf(tmp.sym, VarY, xt)

        var buf = createTokenBuf(3)
        if tmp.kind == UsesTempPtr:
          copyIntoKind buf, DerefX, info:
            buf.addSymUse tmp.sym, info
        else:
          buf.addSymUse tmp.sym, info

        copyIntoKind dest, IteV, info:
          copyIntoKind dest, NotX, info:
            trInstanceofImpl c, dest, beginRead(buf), typ, info
          copyIntoKind dest, StmtsS, info:
            copyIntoKind dest, CallS, info:
              dest.addSymUse(pool.symId("nimInvalidObjConv.0." & SystemModuleSuffix), info)
              dest.addStrLit asNimCode(typ)
          dest.addDotToken()

      # Negative value means we need to produce a runtime check and a cast:
      copyIntoKind dest, DerefX, info:
        copyIntoKind dest, CastX, info:
          copyIntoKind dest, PtrT, info:
            dest.addSubtree typ
          copyIntoKind dest, AddrX, info:
            var bufn = beginRead(buf)
            tr c, dest, bufn
    n = objStart; skip n
  else:
    let isPtr = typ.typeKind in {RefT, PtrT}
    if isPtr:
      # to preserve the refcount field position, cast entire pointer
      # works since the supertype is always the first field
      dest.addParLe(CastX, info)
      dest.addSubtree typ
      skip n
      tr c, dest, n
      dest.addParRi(n.endInfo)
      n = objStart; skip n
    else:
      n = nn
      copyInto dest, n:
        while n.hasMore:
          tr c, dest, n
  # store back:
  nn = n

proc trLocal(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let kind = n.symKind
  copyInto dest, n:
    c.typeCache.takeLocalHeader(dest, n, kind)
    tr(c, dest, n)

proc trScope(c: var Context; dest: var TokenBuf; n: var Cursor) =
  c.typeCache.openScope()
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    while n.hasMore:
      tr c, dest, n
  dest.addParRi()
  c.typeCache.closeScope()

proc tr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  case n.kind
  of Symbol, SymbolDef, Ident, IntLit, UIntLit, FloatLit, CharLit, StrLit, UnknownToken, DotToken, EofToken:
    takeTree dest, n
  of TagLit:
    case n.exprKind
    of CallKinds - {ProccallX}:
      trCall c, dest, n, false
    of ProccallX:
      trProcCall c, dest, n
    of OconstrX:
      trObjConstr c, dest, n
    of BaseobjX:
      trBaseobj c, dest, n
    of InstanceofX:
      trInstanceof c, dest, n
    of NoExpr, ErrX, SufX, AtX, DerefX, DotX, PatX, ParX, AddrX, NilX, InfX, NeginfX, NanX,
       FalseX, TrueX, AndX, OrX, XorX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, AconstrX,
       BracketX, CurlyX, CurlyatX, KvX, OvfX, AddX, SubX, SuccX, PredX, MulX, DivX, ModX, ShrX, ShlX,
       BitandX, BitorX, BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CastX, ConvX, CchoiceX,
       OchoiceX, PragmaxX, QuotedX, HderefX, DdotX, HaddrX, NewrefX, NewobjX, TupX,
       TupconstrX, SetconstrX, TabconstrX, AshrX, HconvX, DconvX, CompilesX, StaticX, DeclaredX,
       DefinedX, AstToStrX, BindSymX, BindSymNameX, HighX, LowX, TypeofX, UnpackX, FieldsX,
       FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX, DefaultobjX, DefaulttupX, DefaultdistinctX,
       Delay0X, SuspendX, ExprX, DoX, ArratX, TupatX, PlussetX, MinussetX, MulsetX, XorsetX,
       EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX, DestroyX, DupX, CopyX, WasmovedX,
       SinkhX, TraceX, InternalTypeNameX, InternalFieldPairsX, FailedX, IsX, EnvpX,
       ToClosureX, PluginCallX:
      # not an expression this pass rewrites, so it is a statement, a type or a
      # container to walk through:
      case n.stmtKind
      of ProcS, FuncS, MethodS, ConverterS:
        trProcDecl c, dest, n
      of LocalDecls:
        trLocal c, dest, n
      of ScopeS:
        trScope c, dest, n
      of MacroS, TemplateS, TypeS:
        takeTree dest, n
      of NoStmt, CallS, CmdS, IteratorS, BlockS, EmitS, AsgnS, IfS, WhenS, BreakS, ContinueS,
         ForS, WhileS, CoroforS, CaseS, LabS, JmpS, RetS, YldS, StmtsS, AlwaysS, PragmasS, PragmaxS,
         InclS, ExclS, IncS, DecS, IncludeS, ImportS, ImportasS, FromimportS, ImportexceptS, ExportS,
         ExportexceptS, CommentS, DiscardS, TryS, RaiseS, UnpackdeclS, AssumeS, AssertS, InvariantS,
         CallstrlitS, InfixS, PrefixS, HcallS, StaticstmtS, BindS, MixinS, UsingS, AsmS,
         DeferS:
        # generic container: copy the head and recurse into the children
        copyInto dest, n:
          while n.hasMore: tr c, dest, n
  else:
    raiseAssert "BUG: unexpected ParRi in vtables_backend.tr" # classic ParRi only

proc wrapperKey(c: Context; cls, wrapper: SymId): string =
  ## The key sem recorded in `cls`'s `(methods)` pragma for the passive method
  ## whose `init` wrapper is `wrapper`, or "". Sem names the method, `cps`
  ## named the wrapper after it, so the entry is found by the same rule.
  result = ""
  for entry in vtables_frontend.loadVTable(cls):
    if coroHelperName(entry.fn, "init", c.moduleSuffix) == wrapper:
      return pool.strings[entry.signature]

proc processMethod(c: var Context; m: MethodDecl; methodName: string) =
  var sig = ""
  if m.passive:
    # The wrapper's params are not the method's — they end in the caller's
    # continuation — but sem's record of the method's signature still is.
    sig = wrapperKey(c, m.cls, m.name)
  if sig.len == 0:
    sig = methodKey(methodName, m.params)
  # see if this is an override:
  for inh in inheritanceChain(m.cls):
    let methodIndex = c.vtables.getOrQuit(inh).signatureToIndex.getOrDefault(sig, -1)
    if methodIndex != -1:
      # register as override:
      c.vtables.getOrQuit(m.cls).methods[methodIndex] = m.name
      return
  # not an override, register as a new base method:
  let myVt = addr c.vtables.getOrQuit(m.cls)
  let idx = myVt[].methods.len
  myVt[].methods.add m.name
  myVt[].signatureToIndex[sig] = idx

proc processMethods(c: var Context) =
  # Methods are fundamentally different from other type-bound symbols in
  # that we need to know the base class's entire vtable so that we know
  # which slots to inherit and which to override. This means we need to
  # load an entire vtable from the module that declares the base class.
  for i in 0 ..< c.classes.len:
    let entry = c.classes[i]
    if entry[1]:
      let cls = entry[0]
      # inherit methods from parent class:
      let parent = c.vtables.getOrQuit(cls).parent
      if parent != SymId(0):
        if parent notin c.vtables:
          loadVTable c, parent
        let parentMethods = c.vtables.getOrQuit(parent).methods
        let parentSig = c.vtables.getOrQuit(parent).signatureToIndex
        let mine = addr c.vtables.getOrQuit(cls)
        mine[].methods = parentMethods
        mine[].signatureToIndex = parentSig
      for j in 0 ..< c.methodDecls.len:
        if c.methodDecls[j].cls == cls:
          let m = c.methodDecls[j] # copies a `Cursor`: only the matches pay
          var methodName = pool.symBasename(m.name)
          # The synthesized virtual `=destroy`/`=trace` object hooks are named
          # `=destroy_<mangledType>` / `=trace_<mangledType>`. Normalize to the
          # bare hook name so `methodKey` routes them through the canonical
          # destroy/trace signature — the same key the frontend writes into the
          # exported `(methods)` pragma (see derefs.trType). Otherwise the
          # collected method (per-type name key) and the pragma entry (canonical
          # key) land in different vtable slots, and a foreign consumer — which
          # only sees the pragma — dispatches the destroy through the wrong slot
          # (running the base hook instead of the derived one, or leaking).
          if methodName == "=destroy" or methodName.startsWith("=destroy_"):
            methodName = "=destroy"
          elif methodName == "=trace" or methodName.startsWith("=trace_"):
            methodName = "=trace"
          processMethod c, m, methodName
      # Also load methods from the frontend pragmas (for imported generic instances)
      let diff = vtables_frontend.loadVTable(cls)
      for entry in diff:
        let sig = pool.strings[entry.signature]
        let fn = slotTarget(entry.fn)
        let vt = addr c.vtables.getOrQuit(cls)
        let idx = vt[].signatureToIndex.getOrDefault(sig, -1)
        if idx == -1:
          vt[].methods.add fn
          vt[].signatureToIndex[sig] = vt[].methods.len - 1
        else:
          vt[].methods[idx] = fn

func registerClass(c: var Context; cls: SymId; inThisModule: bool) =
  for i in 0 ..< c.classes.len:
    if c.classes[i][0] == cls:
      # inThisModule must be "sticky" so do not always overwrite this value:
      if inThisModule: c.classes[i][1] = true
      return
  c.classes.add (cls, inThisModule)

proc collectClass(c: var Context; n: var Cursor) =
  let d = takeTypeDecl(n, SkipFinalParRi)
  var isClass = false
  if d.isGeneric:
    isClass = false
  elif hasPragma(d.pragmas, InheritableP):
    isClass = true
  else:
    var b = d.body
    if b.typeKind in {RefT, PtrT}: inc b
    if b.typeKind == ObjectT:
      inc b
      isClass = b.kind != DotToken
  if isClass:
    let cls = d.name.symId
    # reasonably cheap way to get a topological order:
    var deps = newSeq[SymId]()
    var firstDep = SymId(0)
    for inh in inheritanceChain(cls):
      if firstDep == SymId(0): firstDep = inh
      deps.add inh
    # reverse:
    for i in 0 ..< deps.len div 2:
      swap deps[i], deps[deps.len - 1 - i]
    for i in 0 ..< deps.len:
      registerClass c, deps[i], false
    deps.add cls # add `self` for the display
    c.vtables[cls] = VTable(display: ensureMove deps, methods: @[], parent: firstDep, state: Mine)
    registerClass c, cls, true

proc collectMethods(c: var Context; n: var Cursor) =
  # we only care about top level methods
  case n.stmtKind
  of StmtsS, AlwaysS:
    n.into:
      while n.hasMore:
        collectMethods c, n
  of MethodS:
    let orig = n
    let r = takeRoutine(n, SkipFinalParRi)
    if not r.isGeneric:
      var p = r.params
      if p.isTagLit:
        p = sub(p) # peek at the first param only, never left
        let param = takeLocal(p, SkipFinalParRi)
        let cls = getClass(param.typ)
        if cls == SymId(0):
          error "cannot attach method to type " & typeToString(param.typ)
        else:
          # we might not have registered the class yet, so we use a single flat `methodDecls` list.
          # A `.passive` method reaches here as its `init` wrapper: `cps`
          # turned the state proc into a plain `proc`; see `slotTarget`.
          c.methodDecls.add MethodDecl(cls: cls, name: r.name.symId, params: r.params,
                                       passive: hasPragma(r.pragmas, PassiveP))
      else:
        error "method needs a first parameter of the class type: " & toString(orig, false)
  of TypeS:
    collectClass c, n
  of CallS, CmdS, GvarS, TvarS, VarS, ConstS, ResultS, GletS, TletS,
     LetS, CursorS, PatternvarS, ProcS, FuncS, IteratorS, ConverterS,
     MacroS, TemplateS, BlockS, EmitS, AsgnS, ScopeS, IfS, WhenS,
     BreakS, ContinueS, ForS, WhileS, CoroforS, CaseS, RetS, YldS,
     PragmasS, PragmaxS, InclS, ExclS, IncS, DecS, IncludeS, ImportS, ImportasS,
     FromimportS, ImportexceptS, ExportS, ExportexceptS, CommentS,
     DiscardS, TryS, RaiseS, UnpackdeclS, AssumeS, AssertS, InvariantS, CallstrlitS,
     InfixS, PrefixS, HcallS, StaticstmtS, BindS, MixinS, UsingS, AsmS,
     DeferS, LabS, JmpS, NoStmt:
    skip n

proc emitVTables(c: var Context; dest: var TokenBuf) =
  # Used the `mpairs` and `mitems` here to avoid copies. The table is moved out
  # of `c` for the loop: `getVTableName` takes `c` as `var`.
  var vtables = move c.vtables
  for cls, vtab in mpairs vtables:
    if vtab.state != Mine: continue
    var displayName = SymId(0)
    if vtab.display.len > 0:
      displayName = computeVTableName(c, cls, "dy")
      dest.copyIntoKind ConstS, NoLineInfo:
        dest.addSymDef displayName, NoLineInfo
        dest.addIdent "x", NoLineInfo # export the vtable!
        dest.addEmpty() # pragmas
        dest.copyIntoKind UarrayT, NoLineInfo:
          dest.copyIntoKind UT, NoLineInfo:
            dest.addIntLit 32, NoLineInfo
          #dest.addIntLit vtab.display.len, NoLineInfo
        dest.copyIntoKind AconstrX, NoLineInfo:
          dest.copyIntoKind UarrayT, NoLineInfo:
            dest.copyIntoKind UT, NoLineInfo:
              dest.addIntLit 32, NoLineInfo
          for d in vtab.display:
            dest.addUIntLit uhash(pool.symString(d)), NoLineInfo

    dest.copyIntoKind ConstS, NoLineInfo:
      dest.addSymDef getVTableName(c, cls), NoLineInfo
      dest.addIdent "x", NoLineInfo # export the vtable!
      dest.addEmpty() # pragmas
      dest.addSymUse pool.symId("Rtti.0." & SystemModuleSuffix), NoLineInfo
      dest.copyIntoKind OconstrX, NoLineInfo:
        dest.addSymUse pool.symId("Rtti.0." & SystemModuleSuffix), NoLineInfo

        dest.addParLe KvU, NoLineInfo
        dest.addSymUse pool.symId(DisplayLenField), NoLineInfo
        dest.addIntLit vtab.display.len, NoLineInfo
        dest.addParRi() # KvU

        dest.addParLe KvU, NoLineInfo
        dest.addSymUse pool.symId(DisplayField), NoLineInfo
        if displayName != SymId(0):
          # The display's ADDRESS, spelled out: a bare symbol means its value, and
          # no backend may decay an array to a pointer. The cast turns the
          # pointer-to-array into the field's `ptr u32` and, in C, drops `const`.
          copyIntoKind dest, CastX, NoLineInfo:
            copyIntoKind dest, PtrT, NoLineInfo:
              copyIntoKind dest, UT, NoLineInfo:
                dest.addIntLit 32, NoLineInfo
            copyIntoKind dest, AddrX, NoLineInfo:
              dest.addSymUse displayName, NoLineInfo
        else:
          dest.addParPair NilX, NoLineInfo
        dest.addParRi() # KvU

        dest.addParLe KvU, NoLineInfo
        dest.addSymUse pool.symId(MethodsField), NoLineInfo
        if vtab.methods.len > 0:
          dest.addParLe AconstrX, NoLineInfo
          # array constructor also starts with a type, yuck:
          dest.copyIntoKind UarrayT, NoLineInfo:
            dest.addParPair PointerT, NoLineInfo
          for m in vtab.methods:
            dest.copyIntoKind CastX, NoLineInfo:
              dest.addParPair PointerT, NoLineInfo
              dest.addSymUse m, NoLineInfo
          dest.addParRi() # AconstrX
        else:
          # flexible array needs at least one element:
          dest.copyIntoKind AconstrX, NoLineInfo:
            dest.addParPair PointerT, NoLineInfo
            dest.addParPair NilX, NoLineInfo
        dest.addParRi() # KvU
  c.vtables = move vtables

proc transformVTables*(pass: var Pass; needsXelim: var bool) =
  var n = pass.n  # Extract cursor locally
  var c = Context(
    typeCache: createTypeCache(pass.bits),
    moduleSuffix: pass.moduleSuffix,
    needsXelim: needsXelim,
    getRttiSym: pool.symId("getRtti.0." & SystemModuleSuffix)
  )
  c.typeCache.openScope()

  var n2 = n
  collectMethods c, n2
  processMethods c

  assert n.stmtKind == StmtsS
  pass.dest.addParLe(n.cursorTagId, n.info)
  inc n

  emitVTables c, pass.dest

  while n.hasMore: tr c, pass.dest, n
  pass.dest.addParRi()

  c.typeCache.closeScope()
  needsXelim = c.needsXelim
