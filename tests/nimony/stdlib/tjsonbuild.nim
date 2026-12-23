# The builder API of `std/json`, from a module that imports nothing below it.

import std / [assertions, json]

proc countdown(t: var JsonTree; n: int) =
  ## The shape depends on run-time data: one array nested in the next.
  t.buildArray:
    t.addValue n
    if n > 0: countdown(t, n - 1)

block scalars:
  var a = createJsonTree()
  a.addNull()
  assert $a == "null"
  var b = createJsonTree()
  b.addValue "q\"q"
  assert $b == "\"q\\\"q\""

block nested:
  var t = createJsonTree()
  t.buildObject:
    t.addMember "name", "tiramisu"
    t.addMember "layers", 3
    t.addMember "price", 4.5
    t.addMember "fresh", true
    t.addMember "tags", @["coffee", "cacao"]
    t.buildMember "note":
      t.addNull()
    t.buildMember "empty":
      t.buildObject:
        discard
    t.buildMember "deep":
      countdown t, 2
  let want = """{"name":"tiramisu","layers":3,"price":4.5,"fresh":true,"tags":["coffee","cacao"],"note":null,"empty":{},"deep":[2,[1,[0]]]}"""
  assert $t == want
  assert t{"layers"}.getInt == 3
  assert t.root.len == 8
  var back = parseJson($t)
  assert not hasError(back)
  assert $back == want

block copiedNode:
  # a node of another tree, which has pools of its own
  var src = parseJson("""{"a":[1,{"b":"text"}],"c":null}""")
  var t = createJsonTree()
  t.buildArray:
    t.addValue src{"a"}
    t.addValue src.root
  assert $t == """[[1,{"b":"text"}],{"a":[1,{"b":"text"}],"c":null}]"""
