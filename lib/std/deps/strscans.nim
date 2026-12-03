# `scanf`, `scanp` and `scanTuple` code generation.
#
# The scanner front end is deliberately a template plugin: Nimony does not
# support `varargs[untyped]` macro parameters yet, and the plugin receives the
# pattern AST exactly as written. Runtime helpers live in `std/parseutils` so
# this file only has to build calls to them.

import plugins, nimparser
import std/[parseutils, strscans]

type
  Triple = object
    initCode: NifCursor
    cond: NifCursor
    action: NifCursor

  ScanKind = enum
    skLiteral, skString, skChar, skInt, skBin, skOct, skHex, skFloat,
    skWhitespace, skUntil, skUserMatcher, skUserSkip, skFullMatch

  ScanStep = object
    kind: ScanKind
    text: string
    minLen: int

  AtomKind = enum
    akChar, akSet

proc snap(b: var NifBuilder): NifCursor {.inline.} =
  if b.isEmpty: NifCursor() else: snapshot(b)

proc addAll(dest: var NifBuilder; c: NifCursor) =
  var cc = c
  while cc.hasMore:
    dest.takeTree cc

proc symCursor(s: SymId; info: LineInfo = NoLineInfo): NifCursor =
  var b = createTree()
  b.addSymUse(s, info)
  snap(b)

proc identCursor(text: string; info: LineInfo = NoLineInfo): NifCursor =
  var b = createTree()
  b.addIdent(text)
  snap(b)

proc intCursor(value: int; info: LineInfo = NoLineInfo): NifCursor =
  var b = createTree()
  b.addIntLit(value)
  snap(b)

proc strCursor(value: string; info: LineInfo = NoLineInfo): NifCursor =
  var b = createTree()
  b.addStrLit(value)
  snap(b)

proc boolCursor(value: bool; info: LineInfo = NoLineInfo): NifCursor =
  var b = createTree()
  if value: b.addIdent("true") else: b.addIdent("false")
  snap(b)

proc bindHelper(dest: var NifBuilder; name: string) =
  case name
  of "parseInt": dest.bindSym "parseInt"
  of "parseBin": dest.bindSym "parseBin"
  of "parseOct": dest.bindSym "parseOct"
  of "parseHex": dest.bindSym "parseHex"
  of "parseFloat": dest.bindSym "parseFloat"
  of "parseIdent": dest.bindSym "parseIdent"
  of "parseChar": dest.bindSym "parseChar"
  of "parseUntil": dest.bindSym "parseUntil"
  of "skip": dest.bindSym "skip"
  of "skipWhitespace": dest.bindSym "skipWhitespace"
  of "scanfBind": dest.bindSym "scanfBind"
  of "ScanfInt": dest.bindSym "ScanfInt"
  of "ScanfBin": dest.bindSym "ScanfBin"
  of "ScanfOct": dest.bindSym "ScanfOct"
  of "ScanfHex": dest.bindSym "ScanfHex"
  of "ScanfFloat": dest.bindSym "ScanfFloat"
  of "ScanfIdent": dest.bindSym "ScanfIdent"
  of "ScanfChar": dest.bindSym "ScanfChar"
  of "ScanfUntil": dest.bindSym "ScanfUntil"
  else: dest.addIdent(name)

proc addCall(dest: var NifBuilder; name: string; args: openArray[NifCursor];
             info: LineInfo) =
  dest.withTree CallS, info:
    bindHelper(dest, name)
    for a in args:
      dest.addSubtree(a)

proc callCursor(name: string; args: openArray[NifCursor];
                info: LineInfo): NifCursor =
  var b = createTree()
  addCall(b, name, args, info)
  snap(b)

proc addInfix(dest: var NifBuilder; op: string; a, b: NifCursor;
              info: LineInfo) =
  dest.withTree InfixX, info:
    dest.addIdent(op)
    dest.addSubtree(a)
    dest.addSubtree(b)

proc addLenCall(dest: var NifBuilder; input: NifCursor; info: LineInfo) =
  dest.withTree CallS, info:
    dest.bindSym "len"
    dest.addSubtree(input)

proc addIncCall(dest: var NifBuilder; index, step: NifCursor;
                info: LineInfo) =
  dest.withTree CallS, info:
    dest.bindSym "inc"
    dest.addSubtree(index)
    dest.addSubtree(step)

proc addLet(dest: var NifBuilder; s: SymId; value: NifCursor;
            info: LineInfo) =
  dest.withTree LetS, info:
    dest.addSymDef(s, info)
    dest.addEmptyNode3(info)
    dest.addSubtree(value)

proc addVar(dest: var NifBuilder; s: SymId; value: NifCursor;
            info: LineInfo) =
  dest.withTree VarS, info:
    dest.addSymDef(s, info)
    dest.addEmptyNode3(info)
    dest.addSubtree(value)

proc addAsgnBool(dest: var NifBuilder; s: SymId; value: bool;
                 info: LineInfo) =
  dest.withTree AsgnS, info:
    dest.addSymUse(s, info)
    dest.addIdent(if value: "true" else: "false")

proc addBreak(dest: var NifBuilder; info: LineInfo) =
  dest.withTree BreakS, info:
    dest.addDotToken()

proc addIf(dest: var NifBuilder; cond, body, els: NifCursor;
           info: LineInfo) =
  dest.withTree IfS, info:
    dest.withTree ElifU, info:
      dest.addSubtree(cond)
      dest.withTree StmtsS, info:
        addAll(dest, body)
    if els.hasMore:
      dest.withTree ElseU, info:
        dest.withTree StmtsS, info:
          addAll(dest, els)

proc addGuarded(dest: var NifBuilder; ok: SymId; initCode, cond, action: NifCursor;
                info: LineInfo) =
  var body = createTree()
  addAll(body, initCode)
  if cond.hasMore:
    var thenBody = createTree()
    addAll(thenBody, action)
    var elseBody = createTree()
    addAsgnBool(elseBody, ok, false, info)
    addIf(body, cond, snap(thenBody), snap(elseBody), info)
  else:
    addAll(body, action)
  var okUse = createTree()
  okUse.addSymUse(ok, info)
  addIf(dest, snap(okUse), snap(body), NifCursor(), info)

proc addIfOk(dest: var NifBuilder; ok: SymId; body: NifCursor;
             info: LineInfo) =
  var okUse = createTree()
  okUse.addSymUse(ok, info)
  addIf(dest, snap(okUse), body, NifCursor(), info)

func parseScanfPattern(pattern: string; steps: var seq[ScanStep];
                       err: var string) =
  var p = 0
  while p < pattern.len:
    if pattern[p] != '$':
      let start = p
      while p < pattern.len and pattern[p] != '$': inc(p)
      steps.add ScanStep(kind: skLiteral, text: pattern.substr(start, p-1))
    else:
      inc(p)
      if p >= pattern.len:
        err = "invalid format string"
        return
      case pattern[p]
      of '$':
        steps.add ScanStep(kind: skLiteral, text: "$")
      of 'w':
        steps.add ScanStep(kind: skString)
      of 'c':
        steps.add ScanStep(kind: skChar)
      of 'b':
        steps.add ScanStep(kind: skBin)
      of 'o':
        steps.add ScanStep(kind: skOct)
      of 'i':
        steps.add ScanStep(kind: skInt)
      of 'h':
        steps.add ScanStep(kind: skHex)
      of 'f':
        steps.add ScanStep(kind: skFloat)
      of 's':
        steps.add ScanStep(kind: skWhitespace)
      of '.':
        if p != pattern.len-1:
          err = "invalid format string"
          return
        steps.add ScanStep(kind: skFullMatch)
      of '*', '+':
        let minLen = if pattern[p] == '+': 1 else: 0
        inc(p)
        let start = p
        while p < pattern.len and pattern[p] != '$': inc(p)
        let token = pattern.substr(start, p-1)
        steps.add ScanStep(kind: skUntil, text: token, minLen: minLen)
        if token.len > 0:
          steps.add ScanStep(kind: skLiteral, text: token)
        continue
      of '{':
        inc(p)
        let start = p
        var nesting = 0
        while p < pattern.len:
          case pattern[p]
          of '{': inc(nesting)
          of '}':
            if nesting == 0: break
            dec(nesting)
          else: discard
          inc(p)
        if p >= pattern.len:
          err = "expected closing '}'"
          return
        steps.add ScanStep(kind: skUserMatcher,
                           text: pattern.substr(start, p-1))
      of '[':
        inc(p)
        let start = p
        var nesting = 0
        while p < pattern.len:
          case pattern[p]
          of '[': inc(nesting)
          of ']':
            if nesting == 0: break
            dec(nesting)
          else: discard
          inc(p)
        if p >= pattern.len:
          err = "expected closing ']'"
          return
        steps.add ScanStep(kind: skUserSkip,
                           text: pattern.substr(start, p-1))
      else:
        err = "invalid format string"
        return
      inc(p)

proc startEndsWithDollar(n: NifCursor): bool =
  n.kind == TagLit and n.exprKind == PrefixX and
    firstChild(n).kind == Ident and firstChild(n).identText == "$"

proc emitPlaceholder(src: NifCursor; input, index: NifCursor;
                     dest: var NifBuilder; err: var string) =
  if startEndsWithDollar(src):
    var op = firstChild(src)
    op.skip()
    if op.kind == Ident:
      let name = op.identText
      if name == "input":
        dest.addSubtree(input)
      elif name == "i" or name == "index":
        dest.addSubtree(index)
      elif name == "_" or name == "current":
        dest.withTree AtX, src.info:
          dest.addSubtree(input)
          dest.addSubtree(index)
      else:
        err = "unknown pattern " & name
    else:
      err = "unknown pattern"
  elif src.kind == TagLit:
    var s = src
    dest.copyInto(s):
      while s.hasMore:
        emitPlaceholder(s, input, index, dest, err)
        s.skip()
  else:
    dest.addSubtree(src)

proc placeholderCursor(src, input, index: NifCursor;
                       err: var string): NifCursor =
  var b = createTree()
  emitPlaceholder(src, input, index, b, err)
  snap(b)

proc parseUserExpr(code: string; err: var string): NifCursor =
  result = parseExprSnippet(code, err)

proc addUserCall(dest: var NifBuilder; expr: NifCursor;
                 args: openArray[NifCursor]; info: LineInfo) =
  if expr.kind == TagLit and (expr.exprKind == CallX or expr.exprKind == CmdX):
    var c = firstChild(expr)
    let callee = c
    c.skip()
    dest.withTree CallS, info:
      dest.addSubtree(callee)
      for a in args:
        dest.addSubtree(a)
      while c.hasMore:
        dest.addSubtree(c)
        c.skip()
  else:
    dest.withTree CallS, info:
      dest.addSubtree(expr)
      for a in args:
        dest.addSubtree(a)

proc userCallCursor(expr: NifCursor; args: openArray[NifCursor];
                    info: LineInfo): NifCursor =
  var b = createTree()
  addUserCall(b, expr, args, info)
  snap(b)

proc bindCursor(directive: string; resultVar, input, index: NifCursor;
                extra: openArray[NifCursor]): NifCursor =
  ## `scanfBind(resultVar, directive(), input, index, extra)`: overload
  ## resolution checks the result variable's type against the directive (see
  ## `std/strscans`), and reports a mismatch at the result variable.
  let info = resultVar.info
  var b = createTree()
  b.withTree CallS, info:
    bindHelper(b, "scanfBind")
    b.addSubtree(resultVar)
    b.withTree CallS, info:
      bindHelper(b, directive)
    b.addSubtree(input)
    b.addSubtree(index)
    for e in extra:
      b.addSubtree(e)
  snap(b)

proc emitGuardedCall(dest: var NifBuilder; ok: SymId; name: string;
                     callArgs: openArray[NifCursor]; input: NifCursor;
                     index: NifCursor; resultVar: NifCursor; info: LineInfo) =
  let res = genSym()
  let resUse = symCursor(res, info)
  var initCode = createTree()
  let call = if resultVar.hasMore: bindCursor(name, resultVar, input, index, [])
             else: callCursor(name, callArgs, info)
  addLet(initCode, res, call, info)
  var cond = createTree()
  addInfix(cond, ">", resUse, intCursor(0, info), info)
  var action = createTree()
  addIncCall(action, index, resUse, info)
  addGuarded(dest, ok, snap(initCode), snap(cond), snap(action), info)

proc buildScanfBody(inputArg: NifCursor; pattern: string;
                    results: seq[NifCursor]; err: var string;
                    info: LineInfo): NifBuilder =
  var steps: seq[ScanStep] = @[]
  parseScanfPattern(pattern, steps, err)
  if err.len > 0:
    return createTree()
  var needed = 0
  for step in steps:
    if step.kind in {skString, skChar, skInt, skBin, skOct, skHex, skFloat,
                     skUntil, skUserMatcher}:
      inc(needed)
  if needed != results.len:
    err = "number of variables does not match the pattern: expected " &
          $needed & ", got " & $results.len
    return createTree()

  let inpSym = genSym()
  let idxSym = genSym()
  let okSym = genSym()
  let inp = symCursor(inpSym, info)
  let idx = symCursor(idxSym, info)
  result = createTree()
  var fullMatch = false
  var resultIndex = 0
  result.withTree BlockS, info:
    result.addDotToken()
    result.withTree StmtsS, info:
      result.withTree LetS, info:
        result.addSymDef(inpSym, info)
        result.addEmptyNode3(info)
        result.addSubtree(inputArg)
      result.withTree VarS, info:
        result.addSymDef(idxSym, info)
        result.addEmptyNode3(info)
        result.addIntLit(0)
      result.withTree VarS, info:
        result.addSymDef(okSym, info)
        result.addEmptyNode3(info)
        result.addIdent("true")
      for step in steps:
        case step.kind
        of skLiteral:
          emitGuardedCall(result, okSym, "skip", [inp, strCursor(step.text, info),
                                                 idx], inp, idx, NifCursor(), info)
        of skString:
          emitGuardedCall(result, okSym, "ScanfIdent", [inp, results[resultIndex],
                                                       idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skChar:
          emitGuardedCall(result, okSym, "ScanfChar", [inp, results[resultIndex],
                                                      idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skInt:
          emitGuardedCall(result, okSym, "ScanfInt", [inp, results[resultIndex],
                                                     idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skBin:
          emitGuardedCall(result, okSym, "ScanfBin", [inp, results[resultIndex],
                                                    idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skOct:
          emitGuardedCall(result, okSym, "ScanfOct", [inp, results[resultIndex],
                                                    idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skHex:
          emitGuardedCall(result, okSym, "ScanfHex", [inp, results[resultIndex],
                                                    idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skFloat:
          emitGuardedCall(result, okSym, "ScanfFloat", [inp, results[resultIndex],
                                                      idx], inp, idx,
                          results[resultIndex], info)
          inc(resultIndex)
        of skWhitespace:
          var action = createTree()
          let skipped = genSym()
          let skippedUse = symCursor(skipped, info)
          addLet(action, skipped, callCursor("skipWhitespace", [inp, idx], info),
                 info)
          addIncCall(action, idx, skippedUse, info)
          addIfOk(result, okSym, snap(action), info)
        of skUntil:
          let res = genSym()
          let resUse = symCursor(res, info)
          var initCode = createTree()
          addLet(initCode, res,
                 bindCursor("ScanfUntil", results[resultIndex], inp, idx,
                            [strCursor(step.text, info)]), info)
          var cond = createTree()
          addInfix(cond, ">=", resUse, intCursor(step.minLen, info), info)
          var action = createTree()
          addIncCall(action, idx, resUse, info)
          addGuarded(result, okSym, snap(initCode), snap(cond), snap(action), info)
          inc(resultIndex)
        of skUserMatcher:
          var parseErr = ""
          let expr = parseUserExpr(step.text, parseErr)
          if parseErr.len > 0:
            err = parseErr
            return createTree()
          let call = userCallCursor(expr,
            [inp, results[resultIndex], idx], info)
          let res = genSym()
          let resUse = symCursor(res, info)
          var initCode = createTree()
          addLet(initCode, res, call, info)
          var cond = createTree()
          addInfix(cond, "!=", resUse, intCursor(0, info), info)
          var action = createTree()
          addIncCall(action, idx, resUse, info)
          addGuarded(result, okSym, snap(initCode), snap(cond), snap(action), info)
          inc(resultIndex)
        of skUserSkip:
          var parseErr = ""
          let expr = parseUserExpr(step.text, parseErr)
          if parseErr.len > 0:
            err = parseErr
            return createTree()
          let call = userCallCursor(expr, [inp, idx], info)
          var action = createTree()
          addIncCall(action, idx, call, info)
          addIfOk(result, okSym, snap(action), info)
        of skFullMatch:
          fullMatch = true
      if fullMatch:
        var finalCond = createTree()
        finalCond.withTree InfixX, info:
          finalCond.addIdent("and")
          finalCond.addSymUse(okSym, info)
          finalCond.withTree InfixX, info:
            finalCond.addIdent(">=")
            finalCond.addSubtree(idx)
            addLenCall(finalCond, inp, info)
        result.addSubtree(snap(finalCond))
      else:
        result.addSymUse(okSym, info)

proc transformScanf(input: NifCursor): NifBuilder =
  var args = callArgs(input)
  if not args.hasMore:
    return errorTree("invalid scanf call", input)
  let inputArg = args
  args.skip()
  if not args.hasMore:
    return errorTree("scanf requires a pattern", input)
  let patternArg = args
  args.skip()
  var results: seq[NifCursor] = @[]
  while args.hasMore:
    results.add args
    args.skip()
  if patternArg.kind != StrLit:
    return errorTree("scanf pattern must be a string literal", patternArg)
  var err = ""
  result = buildScanfBody(inputArg, stringValue(patternArg), results, err, input.info)
  if err.len > 0:
    result = errorTree(err, patternArg)

proc addAtomCondition(dest: var NifBuilder; input, index: NifCursor;
                      operand: NifCursor; c: char; kind: AtomKind;
                      info: LineInfo) =
  var first = createTree()
  first.withTree InfixX, info:
    first.addIdent("and")
    first.withTree InfixX, info:
      first.addIdent("<")
      first.addSubtree(index)
      addLenCall(first, input, info)
    if kind == akChar:
      first.withTree InfixX, info:
        first.addIdent("==")
        first.withTree AtX, info:
          first.addSubtree(input)
          first.addSubtree(index)
        first.addCharLit(c)
    else:
      first.withTree InfixX, info:
        first.addIdent("in")
        first.withTree AtX, info:
          first.addSubtree(input)
          first.addSubtree(index)
        first.addSubtree(operand)
  var second = createTree()
  second.withTree InfixX, info:
    second.addIdent("and")
    second.withTree InfixX, info:
      second.addIdent("==")
      second.addSubtree(index)
      addLenCall(second, input, info)
    if kind == akChar:
      second.withTree InfixX, info:
        second.addIdent("==")
        second.addCharLit(c)
        second.addCharLit('\0')
    else:
      second.withTree InfixX, info:
        second.addIdent("in")
        second.addCharLit('\0')
        second.addSubtree(operand)
  dest.withTree InfixX, info:
    dest.addIdent("or")
    dest.addSubtree(snap(first))
    dest.addSubtree(snap(second))

proc childCount(n: NifCursor): int =
  result = 0
  var c = firstChild(n)
  while c.hasMore:
    inc(result)
    c.skip()

proc childAt(n: NifCursor; index: int): NifCursor =
  result = firstChild(n)
  var i = 0
  while i < index and result.hasMore:
    result.skip()
    inc(i)

proc firstIdent(n: NifCursor): string {.inline.} =
  if n.kind == TagLit:
    let c = firstChild(n)
    if c.kind == Ident: c.identText else: ""
  else:
    ""

proc appendAttached(action, attached: NifCursor; info: LineInfo): NifCursor =
  if not attached.hasMore: return action
  var b = createTree()
  addAll(b, attached)
  addAll(b, action)
  snap(b)

proc emitChain(dest: var NifBuilder; items: seq[Triple]; pos: int;
               res: SymId; info: LineInfo) =
  if pos >= items.len:
    dest.withTree AsgnS, info:
      dest.addSymUse(res, info)
      dest.addIdent("true")
  else:
    let t = items[pos]
    addAll(dest, t.initCode)
    if t.cond.hasMore:
      var thenBody = createTree()
      addAll(thenBody, t.action)
      emitChain(thenBody, items, pos+1, res, info)
      dest.withTree IfS, info:
        dest.withTree ElifU, info:
          dest.addSubtree(t.cond)
          dest.withTree StmtsS, info:
            addAll(dest, snap(thenBody))
    else:
      emitChain(dest, items, pos+1, res, info)

proc sequenceFromTriples(items: seq[Triple]; info: LineInfo): Triple =
  result = Triple()
  let res = genSym()
  let resUse = symCursor(res, info)
  var initCode = createTree()
  addVar(initCode, res, boolCursor(false, info), info)
  emitChain(initCode, items, 0, res, info)
  result.initCode = snap(initCode)
  result.cond = resUse

proc optionalFromTriple(child: Triple; info: LineInfo): Triple =
  result = Triple()
  var initCode = createTree()
  addAll(initCode, child.initCode)
  if child.cond.hasMore:
    var body = createTree()
    addAll(body, child.action)
    var cond = child.cond
    addIf(initCode, cond, snap(body), NifCursor(), info)
  result.initCode = snap(initCode)

proc notFromTriple(child: Triple; info: LineInfo; err: var string): Triple =
  result = Triple()
  if not child.cond.hasMore:
    err = "'~' operator applied to a non-condition"
    return Triple()
  var cond = createTree()
  cond.withTree NotX, info:
    cond.addSubtree(child.cond)
  result.initCode = child.initCode
  result.cond = snap(cond)
  result.action = child.action

proc hasNxtCursor(input, index: NifCursor; info: LineInfo): NifCursor =
  var b = createTree()
  b.withTree InfixX, info:
    b.addIdent("<")
    b.addSubtree(index)
    addLenCall(b, input, info)
  snap(b)

proc starFromTriple(child: Triple; input, index: NifCursor;
                    info: LineInfo; err: var string): Triple =
  result = Triple()
  if not child.cond.hasMore:
    err = "'*' operator applied to a non-condition"
    return Triple()
  var loopBody = createTree()
  addAll(loopBody, child.initCode)
  var notCond = createTree()
  notCond.withTree NotX, info:
    notCond.addSubtree(child.cond)
  var breakBody = createTree()
  addBreak(breakBody, info)
  addIf(loopBody, snap(notCond), snap(breakBody), NifCursor(), info)
  addAll(loopBody, child.action)
  var initCode = createTree()
  initCode.withTree WhileS, info:
    initCode.addSubtree(hasNxtCursor(input, index, info))
    initCode.withTree StmtsS, info:
      addAll(initCode, snap(loopBody))
  result.initCode = snap(initCode)

proc choiceFromTriples(a, b: Triple; info: LineInfo; err: var string): Triple =
  result = Triple()
  if not a.cond.hasMore or not b.cond.hasMore:
    err = "'|' operator applied to a non-condition"
    return Triple()
  let res = genSym()
  let resUse = symCursor(res, info)
  var initCode = createTree()
  addVar(initCode, res, boolCursor(false, info), info)
  addAll(initCode, a.initCode)
  var thenBody = createTree()
  addAll(thenBody, a.action)
  thenBody.withTree AsgnS, info:
    thenBody.addSymUse(res, info)
    thenBody.addIdent("true")
  var elseBody = createTree()
  addAll(elseBody, b.initCode)
  var bThen = createTree()
  addAll(bThen, b.action)
  bThen.withTree AsgnS, info:
    bThen.addSymUse(res, info)
    bThen.addIdent("true")
  addIf(elseBody, b.cond, snap(bThen), NifCursor(), info)
  addIf(initCode, a.cond, snap(thenBody), snap(elseBody), info)
  result.initCode = snap(initCode)
  result.cond = resUse

proc makeTriple(it: NifCursor; input, index, attached: NifCursor;
                err: var string; info: LineInfo): Triple

proc makeAtomTriple(it: NifCursor; input, index, attached: NifCursor;
                    kind: AtomKind; info: LineInfo): Triple =
  result = Triple()
  var cond = createTree()
  let c = if kind == akChar: it.charLit else: '\0'
  addAtomCondition(cond, input, index, it, c, kind, info)
  var action = createTree()
  addIncCall(action, index, intCursor(1, info), info)
  result.cond = snap(cond)
  result.action = appendAttached(snap(action), attached, info)

proc makeStringTriple(it: NifCursor; input, index, attached: NifCursor;
                      info: LineInfo): Triple =
  result = Triple()
  let res = genSym()
  let resUse = symCursor(res, info)
  var initCode = createTree()
  addLet(initCode, res, callCursor("skip", [input, it, index], info), info)
  var cond = createTree()
  addInfix(cond, "!=", resUse, intCursor(0, info), info)
  var action = createTree()
  addIncCall(action, index, resUse, info)
  result.initCode = snap(initCode)
  result.cond = snap(cond)
  result.action = appendAttached(snap(action), attached, info)

proc makeCallTriple(it: NifCursor; input, index, attached: NifCursor;
                    err: var string; info: LineInfo): Triple =
  result = Triple()
  let res = genSym()
  let resUse = symCursor(res, info)
  var initCode = createTree()
  var call = createTree()
  if it.kind == Ident:
    call.withTree CallS, info:
      call.addSubtree(it)
      call.addSubtree(input)
      call.addSubtree(index)
  else:
    emitPlaceholder(it, input, index, call, err)
    if err.len > 0:
      return Triple()
  addLet(initCode, res, snap(call), info)
  var cond = createTree()
  addInfix(cond, "!=", resUse, intCursor(0, info), info)
  var action = createTree()
  addIncCall(action, index, resUse, info)
  result.initCode = snap(initCode)
  result.cond = snap(cond)
  result.action = appendAttached(snap(action), attached, info)

proc makePredTriple(it: NifCursor; input, index: NifCursor;
                    err: var string; info: LineInfo): Triple =
  result = Triple()
  var place = it
  if place.kind == TagLit and (place.exprKind == CallX or place.exprKind == CmdX):
    place = childAt(it, 1)
  var cond = placeholderCursor(place, input, index, err)
  result.cond = cond

proc makeAsTriple(it: NifCursor; input, index, attached: NifCursor;
                  err: var string; info: LineInfo): Triple =
  result = Triple()
  let pattern = childAt(it, 1)
  let target = childAt(it, 2)
  if target.kind != Ident:
    err = "invalid 'as' target"
    return Triple()
  var value = createTree()
  if pattern.kind == TagLit and (pattern.exprKind == CallX or
                                 pattern.exprKind == CmdX):
    emitPlaceholder(pattern, input, index, value, err)
  else:
    value.withTree CallS, info:
      value.addSubtree(pattern)
      value.addSubtree(input)
      value.addSubtree(index)
  let valueCur = snap(value)
  var initCode = createTree()
  initCode.withTree LetS, info:
    initCode.addIdent(target.identText)
    initCode.addEmptyNode3(info)
    initCode.addSubtree(valueCur)
  var cond = createTree()
  cond.withTree InfixX, info:
    cond.addIdent("!=")
    cond.addIdent(target.identText)
    cond.addIntLit(0)
  var action = createTree()
  action.withTree CallS, info:
    action.bindSym("inc")
    action.addSubtree(index)
    action.addIdent(target.identText)
  result.initCode = snap(initCode)
  result.cond = snap(cond)
  result.action = appendAttached(snap(action), attached, info)

proc makeCurlyAtTriple(it: NifCursor; input, index, attached: NifCursor;
                       err: var string; info: LineInfo): Triple =
  result = Triple()
  let elem = childAt(it, 0)
  let count = childCount(it)
  if count < 2 or count > 3:
    err = "invalid repetition count"
    return Triple()
  let nCur = childAt(it, 1)
  let mCur = if count == 3: childAt(it, 2) else: nCur
  if nCur.kind != IntLit or mCur.kind != IntLit:
    err = "invalid repetition count"
    return Triple()
  let n = int(nCur.intValue)
  let m = int(mCur.intValue)
  if n < 0 or m < n:
    err = "invalid repetition count"
    return Triple()
  var items: seq[Triple] = @[]
  for i in 1 .. n:
    items.add makeTriple(elem, input, index, attached, err, info)
    if err.len > 0: return Triple()
  for i in n+1 .. m:
    let child = makeTriple(elem, input, index, attached, err, info)
    if err.len > 0: return Triple()
    items.add optionalFromTriple(child, info)
  result = sequenceFromTriples(items, info)

proc makeTriple(it: NifCursor; input, index, attached: NifCursor;
                err: var string; info: LineInfo): Triple =
  result = Triple()
  if it.kind == TagLit and it.exprKind == PrefixX:
    let op = firstIdent(it)
    let child = childAt(it, 1)
    if op == "*":
      let c = makeTriple(child, input, index, attached, err, info)
      if err.len == 0: result = starFromTriple(c, input, index, info, err)
    elif op == "+":
      let c = makeTriple(child, input, index, attached, err, info)
      if err.len == 0:
        let star = starFromTriple(c, input, index, info, err)
        if err.len == 0:
          result = sequenceFromTriples(@[c, star], info)
    elif op == "?":
      let c = makeTriple(child, input, index, attached, err, info)
      if err.len == 0:
        if not c.cond.hasMore:
          err = "'?' operator applied to a non-condition"
        else:
          result = optionalFromTriple(c, info)
    elif op == "~":
      let c = makeTriple(child, input, index, attached, err, info)
      if err.len == 0: result = notFromTriple(c, info, err)
    else:
      err = "invalid prefix pattern"
  elif it.kind == TagLit and it.exprKind == InfixX:
    let op = firstIdent(it)
    if op == "->":
      let pattern = childAt(it, 1)
      let actionNode = childAt(it, 2)
      let action = placeholderCursor(actionNode, input, index, err)
      if err.len == 0:
        result = makeTriple(pattern, input, index, action, err, info)
    elif op == "|":
      let a = makeTriple(childAt(it, 1), input, index, attached, err, info)
      let b = makeTriple(childAt(it, 2), input, index, attached, err, info)
      if err.len == 0: result = choiceFromTriples(a, b, info, err)
    elif op == "^+":
      let a = childAt(it, 1)
      let b = childAt(it, 2)
      let at = makeTriple(a, input, index, attached, err, info)
      let bt = makeTriple(b, input, index, attached, err, info)
      if err.len == 0:
        let ba = sequenceFromTriples(@[bt, at], info)
        let rest = starFromTriple(ba, input, index, info, err)
        if err.len == 0:
          result = sequenceFromTriples(@[at, rest], info)
    elif op == "^*":
      let a = childAt(it, 1)
      let b = childAt(it, 2)
      let at = makeTriple(a, input, index, attached, err, info)
      let bt = makeTriple(b, input, index, attached, err, info)
      if err.len == 0:
        let ba = sequenceFromTriples(@[bt, at], info)
        let rest = starFromTriple(ba, input, index, info, err)
        if err.len == 0:
          let seq = sequenceFromTriples(@[at, rest], info)
          result = optionalFromTriple(seq, info)
    elif op == "as":
      result = makeAsTriple(it, input, index, attached, err, info)
    else:
      result = makeCallTriple(it, input, index, attached, err, info)
  elif it.kind == TagLit and (it.exprKind == CallX or it.exprKind == CmdX) and
      firstIdent(it) == "pred":
    result = makePredTriple(it, input, index, err, info)
  elif it.kind == TagLit and (it.exprKind == ParX or it.exprKind == TupX):
    let count = childCount(it)
    if it.exprKind == ParX and count == 1:
      result = makeTriple(childAt(it, 0), input, index, attached, err, info)
    else:
      var items: seq[Triple] = @[]
      var c = firstChild(it)
      while c.hasMore:
        items.add makeTriple(c, input, index, attached, err, info)
        if err.len > 0: return Triple()
        c.skip()
      result = sequenceFromTriples(items, info)
  elif it.kind == StrLit:
    result = makeStringTriple(it, input, index, attached, info)
  elif it.kind == CharLit:
    result = makeAtomTriple(it, input, index, attached, akChar, info)
  elif it.kind == TagLit and (it.exprKind == CurlyX or it.exprKind == QuotedX):
    result = makeAtomTriple(it, input, index, attached, akSet, info)
  elif it.kind == Ident:
    result = makeCallTriple(it, input, index, attached, err, info)
  elif it.kind == TagLit and it.exprKind == CurlyatX:
    result = makeCurlyAtTriple(it, input, index, attached, err, info)
  elif it.kind == TagLit:
    result = makeCallTriple(it, input, index, attached, err, info)
  else:
    err = "invalid pattern"

proc buildScanpBody(inputArg, indexArg: NifCursor; patterns: seq[NifCursor];
                    err: var string; info: LineInfo): NifBuilder =
  var items: seq[Triple] = @[]
  for p in patterns:
    items.add makeTriple(p, inputArg, indexArg, NifCursor(), err, info)
    if err.len > 0: return createTree()
  let seq = sequenceFromTriples(items, info)
  result = createTree()
  result.withTree BlockS, info:
    result.addDotToken()
    result.withTree StmtsS, info:
      addAll(result, seq.initCode)
      addAll(result, seq.action)
      result.addSubtree(seq.cond)

proc transformScanp(input: NifCursor): NifBuilder =
  var args = callArgs(input)
  if not args.hasMore:
    return errorTree("invalid scanp call", input)
  let inputArg = args
  args.skip()
  if not args.hasMore:
    return errorTree("scanp requires an index", input)
  let indexArg = args
  args.skip()
  var patterns: seq[NifCursor] = @[]
  while args.hasMore:
    patterns.add args
    args.skip()
  var err = ""
  result = buildScanpBody(inputArg, indexArg, patterns, err, input.info)
  if err.len > 0:
    result = errorTree(err, input)

proc resultTypeFor(step: ScanStep; matcherTypes: seq[NifCursor];
                   nextMatcher: var int; err: var string;
                   info: LineInfo): NifCursor =
  case step.kind
  of skString, skUntil: result = identCursor("string", info)
  of skChar: result = identCursor("char", info)
  of skInt, skBin, skOct, skHex: result = identCursor("int", info)
  of skFloat: result = identCursor("float", info)
  of skUserMatcher:
    if nextMatcher >= matcherTypes.len:
      err = "missing matcher type"
      return NifCursor()
    result = matcherTypes[nextMatcher]
    inc(nextMatcher)
  else: result = NifCursor()

proc defaultCursor(t: NifCursor; info: LineInfo): NifCursor =
  var b = createTree()
  b.withTree CallS, info:
    b.addIdent("default")
    b.addSubtree(t)
  snap(b)

proc transformScanTuple(input: NifCursor): NifBuilder =
  var args = callArgs(input)
  if not args.hasMore:
    return errorTree("invalid scanTuple call", input)
  let inputArg = args
  args.skip()
  if not args.hasMore:
    return errorTree("scanTuple requires a pattern", input)
  let patternArg = args
  args.skip()
  var matcherTypes: seq[NifCursor] = @[]
  while args.hasMore:
    matcherTypes.add args
    args.skip()
  if patternArg.kind != StrLit:
    return errorTree("scanTuple pattern must be a string literal", patternArg)
  var steps: seq[ScanStep] = @[]
  var err = ""
  parseScanfPattern(stringValue(patternArg), steps, err)
  if err.len > 0:
    return errorTree(err, patternArg)

  var tempSyms: seq[SymId] = @[]
  var tempTypes: seq[NifCursor] = @[]
  var results: seq[NifCursor] = @[]
  var nextMatcher = 0
  for step in steps:
    if step.kind in {skString, skChar, skInt, skBin, skOct, skHex, skFloat,
                     skUntil, skUserMatcher}:
      let typ = resultTypeFor(step, matcherTypes, nextMatcher, err, input.info)
      if err.len > 0:
        return errorTree(err, patternArg)
      let s = genSym()
      tempSyms.add s
      tempTypes.add typ
      results.add symCursor(s, input.info)

  var scanBody = createTree()
  scanBody = buildScanfBody(inputArg, stringValue(patternArg), results, err,
                            input.info)
  if err.len > 0:
    return errorTree(err, patternArg)
  let scanCursor = snap(scanBody)
  let successSym = genSym()
  result = createTree()
  result.withTree BlockS, input.info:
    result.addDotToken()
    result.withTree StmtsS, input.info:
      for i in 0 ..< tempSyms.len:
        var initCode = createTree()
        addVar(initCode, tempSyms[i], defaultCursor(tempTypes[i], input.info),
               input.info)
        addAll(result, snap(initCode))
      var successDecl = createTree()
      addVar(successDecl, successSym, scanCursor, input.info)
      addAll(result, snap(successDecl))
      result.withTree TupX, input.info:
        result.addSymUse(successSym, input.info)
        for s in tempSyms:
          result.addSymUse(s, input.info)

proc transform(input: NifCursor): NifBuilder =
  let name = pluginName(input)
  case name
  of "scanf": result = transformScanf(input)
  of "scanp": result = transformScanp(input)
  of "scanTuple": result = transformScanTuple(input)
  else: result = errorTree("unknown strscans plugin call", input)

saveTree transform(loadPluginInput())
