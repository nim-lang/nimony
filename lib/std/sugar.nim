## This module implements syntactic sugar based on Nim's macro system.
## For now it offers `collect`.

import std/macros

macro collect*(init, body: untyped): untyped =
  ## Comprehension for seqs/sets/tables. The last expression of `body` is
  ## collected: a plain expression is `add`ed, `{v}` is `incl`ed and
  ## `{k: v}` is stored as `res[k] = v`.
  ##
  ## `init` is the initializer: `newSeq`, `initHashSet`, `initTable` or
  ## a call of one with arguments (`newSeqOfCap(4)`). Its type parameters
  ## are filled in from the type of the collected expression. An initializer
  ## that is already instantiated (`newSeq[int]()`) is used as it is. Pass
  ## `nil` to pick the initializer from the form of the collected expression.
  ##
  ## ```nim
  ## let xs = collect(newSeq, for i in 1 .. 3: i * 2)
  ## assert xs == @[2, 4, 6]
  ## ```
  proc isBranching(n: NimNode): bool =
    n.kind in {nnkIfStmt, nnkIfExpr, nnkCaseStmt, nnkWhenStmt, nnkTryStmt}

  proc isNesting(n: NimNode): bool =
    n.kind in {nnkStmtList, nnkStmtListExpr, nnkBlockStmt, nnkBlockExpr,
      nnkWhileStmt, nnkForStmt, nnkElifBranch, nnkElse, nnkOfBranch,
      nnkExceptBranch}

  proc findLeaf(n: NimNode): NimNode =
    ## the collected expression: the last statement of the last statement...
    result = n
    while (isNesting(result) or isBranching(result)) and result.len > 0:
      result = result[result.len - 1]

  proc replaceLeaves(n: NimNode; mode: string; res: NimNode): NimNode =
    ## Copies `n` with every collected expression `e` replaced: by the
    ## statement that collects `e` into `res` when `mode` is "add", by the key
    ## or the value of `e` when `mode` is "key" or "value".
    if isNesting(n) and n.len > 0:
      result = copyNimTree(n)
      result[result.len - 1] = replaceLeaves(n[n.len - 1], mode, res)
    elif isBranching(n):
      result = copyNimTree(n)
      var i = if n.kind == nnkCaseStmt: 1 else: 0
      while i < n.len:
        result[i] = replaceLeaves(n[i], mode, res)
        inc i
    elif n.kind == nnkTableConstr and n.len == 1 and n[0].kind == nnkExprColonExpr:
      if mode == "key":
        result = n[0][0]
      elif mode == "value":
        result = n[0][1]
      else:
        result = newAssignment(newTree(nnkBracketExpr, [res, n[0][0]]), n[0][1])
    elif n.kind == nnkCurly and n.len == 1:
      if mode == "add":
        result = newCall(newDotExpr(res, ident("incl")), [n[0]])
      else:
        result = n[0]
    elif mode == "add":
      result = newCall(newDotExpr(res, ident("add")), [n])
    else:
      result = n

  proc typeOfLeaves(body: NimNode; mode: string): NimNode =
    newCall(ident("typeof"), [replaceLeaves(body, mode, newEmptyNode())])

  let leaf = findLeaf(body)
  let isTable = leaf.kind == nnkTableConstr and leaf.len == 1 and
    leaf[0].kind == nnkExprColonExpr
  let isSet = leaf.kind == nnkCurly and leaf.len == 1
  var call: NimNode
  if init.kind == nnkCall and init.len > 0 and init[0].kind == nnkBracketExpr:
    call = init
  else:
    var callee: NimNode
    if init.kind == nnkNilLit:
      callee = ident(if isTable: "initTable" elif isSet: "initHashSet" else: "newSeq")
    elif init.kind == nnkCall:
      callee = init[0]
    else:
      callee = init
    var inst = newTree(nnkBracketExpr, [callee])
    if isTable:
      inst.add typeOfLeaves(body, "key")
    inst.add typeOfLeaves(body, "value")
    call = newCall(inst, [])
    if init.kind == nnkCall:
      var i = 1
      while i < init.len:
        call.add init[i]
        inc i

  let res = ident("collectResult")
  result = newTree(nnkBlockExpr, [newEmptyNode(), newTree(nnkStmtList, [
    newVarStmt(res, call),
    replaceLeaves(body, "add", res),
    res])])

template collect*(body: untyped): untyped =
  ## `collect` with the initializer picked from the form of the collected
  ## expression: `newSeq` for a plain expression, `initHashSet` for `{v}`
  ## and `initTable` for `{k: v}`.
  collect(nil, body)
