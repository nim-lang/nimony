# issue #3841: a block for an `untyped` parameter was checked before the
# expansion as well, which took exponential time for nested blocks

import std/[assertions, syncio]

template inner(body: untyped) =
  body

template wrap(body: untyped) =
  inner:
    body

proc nested =
  var x = 0
  wrap:
    wrap:
      wrap:
        wrap:
          wrap:
            wrap:
              wrap:
                wrap:
                  wrap:
                    wrap:
                      wrap:
                        wrap:
                          wrap:
                            wrap:
                              wrap:
                                wrap:
                                  wrap:
                                    wrap:
                                      wrap:
                                        wrap:
                                          wrap:
                                            wrap:
                                              wrap:
                                                wrap:
                                                  inc x
  assert x == 1

nested()

# the same with the method call syntax, and an argument in front of the block:
type
  Tree = object
    depth, maxDepth: int

template scope(t: var Tree; name: string; body: untyped) =
  inc t.depth
  if t.depth > t.maxDepth: t.maxDepth = t.depth
  wrap:
    body
  dec t.depth

proc build(t: var Tree) =
  t.scope "a":
    t.scope "a":
      t.scope "a":
        t.scope "a":
          t.scope "a":
            t.scope "a":
              t.scope "a":
                t.scope "a":
                  t.scope "a":
                    t.scope "a":
                      t.scope "a":
                        t.scope "a":
                          t.scope "a":
                            t.scope "a":
                              t.scope "a":
                                t.scope "a":
                                  t.scope "a":
                                    t.scope "a":
                                      t.scope "a":
                                        t.scope "a":
                                          t.scope "a":
                                            t.scope "a":
                                              t.scope "a":
                                                t.scope "a":
                                                  discard

var t = Tree()
build t
assert t.depth == 0
assert t.maxDepth == 24

# an overload set:
template pick(x: int; body: untyped): string =
  body
  "untyped"

template pick(x: int; y, z: int): string =
  "int " & $(x + y + z)

var calls = 0
assert pick(1, 2, 3) == "int 6"
let s = pick(1):
  inc calls
assert s == "untyped"
assert calls == 1

# a block that is not used is not checked, one that is used twice declares
# its variables twice:
template ignore(body: untyped) =
  discard

template twice(body: untyped) =
  block:
    body
  block:
    body

ignore:
  noSuchRoutine(1)
twice:
  let y = calls
  calls = y + 1
assert calls == 3

# the declarations of a block are visible after the call:
wrap:
  let z = calls + 1
assert z == 4
echo "ok"
