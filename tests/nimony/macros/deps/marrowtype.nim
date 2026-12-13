import std/macros

macro `-->`*(a, b: untyped): untyped =
  ## `() --> T` is `proc (): T {.closure.}`; `a` is the empty `Par` that
  ## `()` parses to in a type section.
  let e = newEmptyNode()
  result = newTree(nnkProcTy, [e, e, e, e, newTree(nnkFormalParams, []), b,
    newTree(nnkPragma, [newIdentNode("closure")]), e, e])
