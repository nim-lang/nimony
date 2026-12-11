#
#
#            Nim's Runtime Library
#        (c) Copyright 2015 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## This module contains procs for `serialization`:idx: and `deserialization`:idx:
## of arbitrary Nim data structures. The serialization format uses `JSON`:idx:.
##
## **Restriction:** For objects, their type is **not** serialized. This means
## essentially that it does not work if the object has some other runtime
## type than its compiletime type.
##
## Basic usage
## ===========
##
##   ```nim
##   type
##     Foo = object
##       id: int
##       bar: string
##
##   let x = Foo(id: 1, bar: "baz")
##   let y = $$x
##   assert y == """{"id": 1, "bar": "baz"}"""
##
##   let z = y.to[:Foo]
##   assert z.id == 1
##   assert z.bar == "baz"
##   ```
##
## See also
## ========
## * `streams module <streams.html>`_
## * `json module <json.html>`_
##
## This is the Nimony port. Nimony has no runtime `typeinfo` module, so the
## implementation dispatches on the static type with overloads instead of
## walking an `Any` value. The public API and the JSON encoding are otherwise
## kept compatible with Nim's `std/marshal`.

import std/[streams, json, tables, intsets, unicode]

{.feature: "untyped".}
  # Generic bodies are checked at instantiation. Without this, the recursive
  # `storeValue`/`loadValue` calls see only the overloads declared so far.
{.feature: "lenientnils".}
  # The format represents a nil ref/pointer as JSON `null`.

func storeValue(s: var string; x: bool; stored: var IntSet) =
  s.add(if x: "true" else: "false")

func storeValue(s: var string; x: char; stored: var IntSet) =
  if ord(x) < 128:
    var str = ""
    str.add x
    s.add escapeJson(str)
  else:
    s.add $ord(x)

func storeValue[T: SomeSignedInt](s: var string; x: T; stored: var IntSet) =
  s.add $x

func storeValue[T: SomeUnsignedInt](s: var string; x: T; stored: var IntSet) =
  s.add $x

func storeValue[T: SomeFloat](s: var string; x: T; stored: var IntSet) =
  s.add $x

func storeValue[T: enum](s: var string; x: T; stored: var IntSet) =
  s.add escapeJson($x)

func storeValue[T: range](s: var string; x: T; stored: var IntSet) =
  when T is enum:
    storeValue(s, $x, stored)
  elif T is char:
    storeValue(s, char(x), stored)
  elif T is uint:
    storeValue(s, uint(x), stored)
  else:
    storeValue(s, int(x), stored)

func storeValue(s: var string; x: string; stored: var IntSet) =
  if x.validateUtf8() == -1:
    s.add escapeJson(x)
  else:
    s.add "["
    var i = 0
    for c in x:
      if i > 0: s.add ", "
      s.add $ord(c)
      inc i
    s.add "]"

func storeValue[T](s: var string; x: seq[T]; stored: var IntSet) =
  s.add "["
  var i = 0
  for it in x:
    if i > 0: s.add ", "
    storeValue(s, it, stored)
    inc i
  s.add "]"

func storeValue[I, T](s: var string; x: array[I, T]; stored: var IntSet) =
  s.add "["
  var i = 0
  for it in x:
    if i > 0: s.add ", "
    storeValue(s, it, stored)
    inc i
  s.add "]"

func storeValue[T](s: var string; x: set[T]; stored: var IntSet) =
  s.add "["
  var i = 0
  for it in x:
    if i > 0: s.add ", "
    s.add $ord(it)
    inc i
  s.add "]"

func storeValue[T: object | tuple](s: var string; x: T; stored: var IntSet) =
  s.add "{"
  var i = 0
  for name, f in fieldPairs(x):
    if i > 0: s.add ", "
    # `fieldPairs` gives the declared names for named tuples and objects, and
    # the synthetic `Field0`, `Field1`, ... names for unnamed tuples.
    s.add escapeJson(name)
    s.add ": "
    storeValue(s, f, stored)
    inc i
  s.add "}"

func storeValue[T](s: var string; x: ref T; stored: var IntSet) =
  if x == nil:
    s.add "null"
  else:
    let p = cast[int](x)
    if stored.containsOrIncl(p):
      s.add $p
    else:
      s.add "["
      s.add $p
      s.add ", "
      storeValue(s, x[], stored)
      s.add "]"

func storeValue[T](s: var string; x: ptr T; stored: var IntSet) =
  if x == nil:
    s.add "null"
  else:
    let p = cast[int](x)
    if stored.containsOrIncl(p):
      s.add $p
    else:
      s.add "["
      s.add $p
      s.add ", "
      storeValue(s, x[], stored)
      s.add "]"

func storeValue[T: proc](s: var string; x: T; stored: var IntSet) =
  {.error: "proc values are not serializable by std/marshal".}

func storeValue(s: var string; x: pointer; stored: var IntSet) =
  s.add $cast[int](x)

func storeValue(s: var string; x: cstring; stored: var IntSet) =
  s.add $cast[int](x)

func loadValue(n: JsonNode; x: var bool; tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JBool: raise ValueError
  x = n.getBool

proc loadValue(n: JsonNode; x: var char; tab: var Table[BiggestInt, uint]) {.raises.} =
  case n.kind
  of JString:
    let str = n.getStr
    if str.len != 1: raise ValueError
    x = str[0]
  of JInt:
    x = char(n.getInt)
  else:
    raise ValueError

func loadValue[T: SomeSignedInt](n: JsonNode; x: var T;
                                 tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JInt: raise ValueError
  x = T(n.getInt)

func loadValue[T: SomeUnsignedInt](n: JsonNode; x: var T;
                                   tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JInt: raise ValueError
  let i = n.getInt
  if i < 0:
    # Nim 2 stores a `uint64` above `high(int64)` as a negative number.
    x = T(i)
  else:
    var c = n
    var opts = JsonOptions()
    x = T(fromJson(c, uint64, opts))

func loadValue[T: SomeFloat](n: JsonNode; x: var T;
                             tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind notin {JInt, JFloat}: raise ValueError
  x = T(n.getFloat)

proc loadValue[T: enum](n: JsonNode; x: var T;
                        tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JString: raise ValueError
  let str = n.getStr
  for i in ord(T.low)..ord(T.high):
    # Walks the ordinals: an enum with holes has no `..` or `items`. A
    # hole's `$` is "", so "" matches only a real member of an ordinal enum.
    let e = cast[T](i)
    if $e == str and (str.len > 0 or T is OrdinalEnum):
      x = e
      return
  raise ValueError

proc loadValue[T: range](n: JsonNode; x: var T;
                         tab: var Table[BiggestInt, uint]) {.raises.} =
  when T is enum:
    if n.kind != JString: raise ValueError
    let str = n.getStr
    for i in ord(T.low)..ord(T.high):
      let e = cast[T](i)
      if $e == str and (str.len > 0 or T is OrdinalEnum):
        x = e
        return
    raise ValueError
  elif T is char:
    var c = '\0'
    loadValue(n, c, tab)
    if c < char(T.low) or c > char(T.high): raise ValueError
    x = T(c)
  elif T is uint:
    var u = 0'u
    loadValue(n, u, tab)
    if u < uint(T.low) or u > uint(T.high): raise ValueError
    x = T(u)
  else:
    var i = 0
    loadValue(n, i, tab)
    if i < int(T.low) or i > int(T.high): raise ValueError
    x = T(i)

proc loadValue(n: JsonNode; x: var string;
               tab: var Table[BiggestInt, uint]) {.raises.} =
  case n.kind
  of JString:
    x = n.getStr
  of JArray:
    var str = ""
    for it in n:
      if it.kind != JInt: raise ValueError
      let code = int(it.getInt)
      if code < 0 or code > 255: raise ValueError
      str.add char(code)
    x = str
  else:
    raise ValueError

proc loadValue[T](n: JsonNode; x: var seq[T];
                  tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JArray: raise ValueError
  x.setLen(0)
  for it in n:
    x.setLen(x.len + 1)
    loadValue(it, x[x.len - 1], tab)

proc loadValue[I, T](n: JsonNode; x: var array[I, T];
                     tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JArray: raise ValueError
  var i = 0
  for it in n:
    if i >= x.len: raise ValueError
    loadValue(it, x[ord(low(x)) + i], tab)
    inc i

proc loadValue[T](n: JsonNode; x: var set[T];
                  tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JArray: raise ValueError
  x = {}
  for it in n:
    if it.kind != JInt: raise ValueError
    x.incl(cast[T](it.getInt))

proc loadValue[T: object | tuple](n: JsonNode; x: var T;
                                  tab: var Table[BiggestInt, uint]) {.raises.} =
  if n.kind != JObject: raise ValueError
  for name, f in fieldPairs(x):
    for key, value in pairs(n):
      if key == name:
        loadValue(value, f, tab)
        break

proc loadValue[T](n: JsonNode; x: var ref T;
                  tab: var Table[BiggestInt, uint]) {.raises.} =
  case n.kind
  of JNull:
    x = nil
  of JInt:
    let slot = n.getInt
    if not tab.hasKey(slot): raise ValueError
    x = cast[ref T](cast[pointer](tab[slot]))
  of JArray:
    new(x)
    var first = true
    var slot = 0
    for it in n:
      if first:
        if it.kind != JInt: raise ValueError
        slot = int(it.getInt)
        tab[slot] = cast[uint](x)
        first = false
      else:
        loadValue(it, x[], tab)
    if first: raise ValueError
  else:
    raise ValueError

proc loadValue[T](n: JsonNode; x: var ptr T;
                  tab: var Table[BiggestInt, uint]) {.raises.} =
  case n.kind
  of JNull:
    x = nil
  of JInt:
    let slot = n.getInt
    if not tab.hasKey(slot): raise ValueError
    x = cast[ptr T](cast[pointer](tab[slot]))
  of JArray:
    var first = true
    var slot = 0
    for it in n:
      if first:
        if it.kind != JInt: raise ValueError
        slot = int(it.getInt)
        let p = alloc0(sizeof(T))
        x = cast[ptr T](p)
        tab[slot] = cast[uint](p)
        first = false
      else:
        loadValue(it, x[], tab)
    if first: raise ValueError
  else:
    raise ValueError

func loadValue[T: proc](n: JsonNode; x: var T;
                        tab: var Table[BiggestInt, uint]) {.raises.} =
  {.error: "proc values are not serializable by std/marshal".}

func loadValue(n: JsonNode; x: var pointer;
               tab: var Table[BiggestInt, uint]) {.raises.} =
  case n.kind
  of JNull:
    x = nil
  of JInt:
    x = cast[pointer](n.getInt)
  else:
    raise ValueError

func loadValue(n: JsonNode; x: var cstring;
               tab: var Table[BiggestInt, uint]) {.raises.} =
  case n.kind
  of JNull:
    x = nil
  of JInt:
    x = cast[cstring](n.getInt)
  else:
    raise ValueError

proc loadAny[T](s: Stream; data: var T) {.raises.} =
  var tree = parseJson(s.readAll())
  if tree.hasError:
    raise IOError
  var tab: Table[BiggestInt, uint] = initTable[BiggestInt, uint]()
  loadValue(tree.root, data, tab)

proc load*[T](s: Stream, data: var T) {.raises.} =
  ## Loads `data` from the stream `s`. Raises an error code in case of an error.
  loadAny(s, data)

proc store*[T](s: Stream, data: sink T) {.raises.} =
  ## Stores `data` into the stream `s`. Raises an error code in case of an error.
  var stored = initIntSet()
  var res = ""
  storeValue(res, data, stored)
  s.write(res)

func `$$`*[T](x: sink T): string =
  ## Returns a string representation of `x` (serialization, marshalling).
  var stored = initIntSet()
  result = ""
  storeValue(result, x, stored)

proc parseTo[T](data: string; result: var T) {.raises.} =
  var tree = parseJson(data)
  if tree.hasError:
    raise IOError
  var tab: Table[BiggestInt, uint] = initTable[BiggestInt, uint]()
  loadValue(tree.root, result, tab)

template initValue[T](x: var T) =
  x = default(T)

proc to*[T](data: string): T {.raises.} =
  ## Reads data and transforms it to a type `T` (deserialization, unmarshalling).
  when T is (proc):
    {.error: "proc values are not serializable by std/marshal".}
  else:
    initValue(result)
    parseTo(data, result)
