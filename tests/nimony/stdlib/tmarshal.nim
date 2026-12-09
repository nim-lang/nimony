import std/[marshal, assertions, streams, syncio]

{.feature: "lenientnils".}

type
  Color = enum
    red, green
  Holey = enum
    hA = 1, hB = 5, hC = 10
  HoleyRange = range[hA..hB]
  Blank = enum
    blankA = "", blankB = "b"
  Foo = object
    id: int
    name: string
    ok: bool
  FooRef = ref Foo
  Pair = tuple[x: int, y: string]
  Triple = array[3, int]
  Colors = set[Color]
  Small = range[0..10]
  URange = range[0'u..10'u]
  ERange = range[red..green]
  CRange = range['a'..'z']
  Node = ref object
    value: int
    next: Node

func encode[T](x: T): string = $$x

proc main() {.raises.} =
  assert encode(42) == "42"
  assert encode((x: 2, y: "b")) == """{"x": 2, "y": "b"}"""
  assert $$42 == "42"
  assert $$true == "true"
  assert $$'A' == "\"A\""
  assert $$'\200' == "200"
  assert ("200".to[:char]) == '\200'
  assert $$"hi" == "\"hi\""
  assert $$red == "\"red\""
  let fv = 1.5
  assert ($$fv).to[:float] == fv
  let uv = 7'u16
  assert ($$uv).to[:uint16] == uv
  for u in [0'u64, uint64(high(int64)), 1'u64 shl 63, high(uint64)]:
    assert ($$u).to[:uint64] == u
  assert $$high(uint64) == "18446744073709551615"
  assert "-1".to[:uint64] == high(uint64) # how Nim 2 stores it
  let seqVal = @[1, 2, 3]
  assert $$seqVal == "[1, 2, 3]"
  let arrVal = [1, 2, 3]
  assert $$arrVal == "[1, 2, 3]"
  let setVal = Colors({red, green})
  assert $$setVal == "[0, 1]"
  let setLoaded = ($$setVal).to[:Colors]
  assert setLoaded == setVal

  let f = Foo(id: 1, name: "baz", ok: true)
  assert $$f == """{"id": 1, "name": "baz", "ok": true}"""
  let g = ($$f).to[:Foo]
  assert g.id == 1
  assert g.name == "baz"
  assert g.ok

  let rv: Small = 4
  assert $$rv == "4"
  assert ($$rv).to[:Small] == rv
  let uv2: URange = 4'u
  assert $$uv2 == "4"
  assert ($$uv2).to[:URange] == uv2
  let ev: ERange = green
  assert $$ev == "\"green\""
  assert ($$ev).to[:ERange] == ev
  assert ($$hB).to[:Holey] == hB
  assert ($$HoleyRange(hB)).to[:HoleyRange] == hB
  assert ($$blankA).to[:Blank] == blankA
  let cv: CRange = 'c'
  assert $$cv == "\"c\""
  assert ($$cv).to[:CRange] == cv

  for bad in ["-1", "11"]:
    try:
      discard bad.to[:Small]
      assert false
    except ErrorCode as e:
      assert e == ValueError
  try:
    discard "11".to[:URange]
    assert false
  except ErrorCode as e:
    assert e == ValueError
  try:
    discard "\"A\"".to[:CRange]
    assert false
  except ErrorCode as e:
    assert e == ValueError
  try:
    discard "\"\"".to[:Holey] # "" is the `$` of a hole, not a member
    assert false
  except ErrorCode as e:
    assert e == ValueError
  try:
    discard "\"\"".to[:HoleyRange]
    assert false
  except ErrorCode as e:
    assert e == ValueError

  let p = (x: 2, y: "b")
  assert $$p == """{"x": 2, "y": "b"}"""
  let q = ($$p).to[:Pair]
  assert q.x == 2
  assert q.y == "b"

  let unnamed = (1, "b")
  assert $$unnamed == """{"Field0": 1, "Field1": "b"}"""
  let unnamed2 = ($$unnamed).to[:typeof(unnamed)]
  assert unnamed2[0] == 1
  assert unnamed2[1] == "b"

  let a = [1, 2, 3]
  let b = ($$a).to[:Triple]
  assert b == a
  let offset: array[5..7, int] = [1, 2, 3]
  assert ($$offset).to[:array[5..7, int]] == offset

  let r = FooRef(id: 3, name: "r", ok: false)
  let text = $$r
  let r2 = text.to[:FooRef]
  assert r2.id == 3
  assert r2.name == "r"
  assert not r2.ok

  var nilRef: FooRef = nil
  assert $$nilRef == "null"
  assert ("null".to[:FooRef]) == nil

  let n1 = Node(value: 1)
  let n2 = Node(value: 2)
  n1.next = n2
  n2.next = n1
  let n3 = ($$n1).to[:Node]
  assert n3.value == 1
  assert n3.next.value == 2
  assert n3.next.next.value == 1

  var s = newStringStream("")
  store(s, f)
  s.setPosition(0)
  var h = Foo()
  load(s, h)
  assert h.id == f.id
  assert h.name == f.name
  assert h.ok

  echo "marshal: OK"

try:
  main()
except:
  quit "tmarshal: unexpected exception"
