#
#
#            Nimony's Runtime Library
#        (c) Copyright 2026 Antonis Geralis
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## Direct JSON formatting without an intermediate DOM or compiler plugin.
##
## Built on Nim's `{"k": v}` array-of-tuples syntax and the `std/system/dollars`
## pattern: `addJson` is the formatting hook (like `addFormatted`) and `%` is
## the entry point (like `&` on tuples). Overload `addJson` for a type to
## control how it serializes inside `%`.
##
## ```nim
## import std/jsonfmt
##
## assert $(%{"x": 1}) == """{"x":1}"""
## assert $(%{"a": %1, "b": %"hi"}) == """{"a":1,"b":"hi"}"""
## assert $(%(1, "two", {"a": 3})) == """[1,"two",{"a":3}]"""
## assert &("""{"key":""", %[1, 2], "}") == """{"key":[1,2]}"""
## ```

import std/[opt, tables]

type
  Json* = distinct string
    ## JSON wire text. Embeds verbatim inside `%` and `std/system/dollars`'s `&`.

const
  JsonNull* = Json("null")

template `$`*(x: Json): string =
  ## Unwraps `x` as a plain `string`.
  string(x)

func len*(s: Json): int {.borrow.}
func `==`*(a, b: Json): bool {.borrow.}

func add(s: var Json; c: char) {.borrow.}
func add(s: var Json; part: string) {.borrow.}
func add(s: var Json; chars: openArray[char]) {.borrow.}
func addInt(s: var Json; x: int64) {.borrow.}
func addInt(s: var Json; x: uint64) {.borrow.}
func addFloat(result: var Json; x: float) {.borrow.}
func addFloat(result: var Json; x: float32) {.borrow.}

func addFormatted*(s: var string; x: Json) {.inline.} =
  ## `std/system/dollars` hook so `Json` interpolates verbatim into `&(...)`.
  s.add string(x)

func addEscaped(s: var Json; c: char) {.inline.} =
  case c
  of '\L': s.add "\\n"
  of '\b': s.add "\\b"
  of '\f': s.add "\\f"
  of '\t': s.add "\\t"
  of '\r': s.add "\\r"
  of '"':  s.add "\\\""
  of '\\': s.add "\\\\"
  else:
    const Hex = "0123456789abcdef"
    s.add "\\u00"
    s.add Hex[ord(c) shr 4]
    s.add Hex[ord(c) and 15]

func addStr(s: var Json; x: string) =
  s.add '"'
  var start = 0
  for i in 0 ..< x.len:
    let c = x[i]
    if c == '"' or c == '\\' or ord(c) < 0x20:
      if i > start:
        s.add toOpenArray(x, start, i - 1)
      addEscaped(s, c)
      start = i + 1
  if start < x.len:
    s.add toOpenArray(x, start, x.len - 1)
  s.add '"'

# `addJson` is the hook behind `%`. It appends a value's JSON text directly
# into `s` without allocating an intermediate tree.

func addJson*(s: var Json; x: Json) {.inline.} =
  ## Appends an already-formatted `Json` value verbatim.
  s.add string(x)

func addJson*(s: var Json; x: string) {.inline.} =
  ## Appends `x` as an escaped JSON string.
  addStr(s, x)

func addJson*(s: var Json; x: cstring) {.inline.} =
  ## Appends `x` as an escaped JSON string.
  addStr(s, $x)

func addJson*(s: var Json; x: char) =
  ## Appends `x` as a one-character escaped JSON string.
  s.add '"'
  if x == '"' or x == '\\' or ord(x) < 0x20:
    addEscaped(s, x)
  else:
    s.add x
  s.add '"'

func addJson*(s: var Json; x: bool) {.inline.} =
  ## Appends `true` or `false`.
  if x: s.add "true" else: s.add "false"

func addJson*[T: SomeSignedInt](s: var Json; x: T) {.inline.} =
  ## Appends `x` in decimal, directly into `s`.
  s.addInt int64(x)

func addJson*[T: SomeUnsignedInt](s: var Json; x: T) {.inline.} =
  ## Appends `x` in decimal, directly into `s`.
  s.addInt uint64(x)

func addJson*[T: SomeFloat](s: var Json; x: T) {.inline, untyped.} =
  ## Appends `x` like `$` does, or `null` for NaN/Inf.
  if x - x != T(0): s.add "null"
  else: s.addFloat x

func addJson*[E: enum](s: var Json; x: E) {.inline.} =
  ## Appends `x` as its stringified enum name.
  addStr(s, $x)

func addJson*[T](s: var Json; x: Opt[T]) {.untyped.} =
  ## Appends the inner value when `some`, or `null` when `none`.
  case x
  of Some(val): s.addJson val
  of None(): s.add "null"

func addJson*[V](s: var Json; x: openArray[(string, V)]) {.untyped.} =
  ## Appends an array or seq of `(string, V)` pairs as a JSON object.
  ## Matches Nim's native `{"k": v}` and `@{"k": v}` table constructors.
  s.add '{'
  for i in 0 ..< x.len:
    if i > 0: s.add ','
    addStr(s, x[i][0])
    s.add ':'
    s.addJson x[i][1]
  s.add '}'

func addJson*[T](s: var Json; x: openArray[T]) {.untyped.} =
  ## Appends `x` as a JSON array.
  s.add '['
  for i in 0 ..< x.len:
    if i > 0: s.add ','
    s.addJson x[i]
  s.add ']'

func addJson*[V; M: Table[string, V] | OrderedTable[string, V]](s: var Json;
    x: M) {.untyped.} =
  ## Appends `x` as a JSON object.
  s.add '{'
  var first = true
  for k, v in pairs(x):
    if not first: s.add ','
    first = false
    addStr(s, k)
    s.add ':'
    s.addJson v
  s.add '}'

func addJson*[O: object](s: var Json; x: O) {.untyped.} =
  ## Appends `x` as a JSON object using its field names.
  s.add '{'
  var first = true
  for name, val in fieldPairs(x):
    if not first: s.add ','
    first = false
    s.add '"'
    s.add name
    s.add "\":"
    s.addJson val
  s.add '}'

func addJson*[T: tuple](s: var Json; x: T) {.untyped.} =
  ## Appends a tuple as a heterogeneous JSON array.
  s.add '['
  var first = true
  for val in fields(x):
    if not first: s.add ','
    first = false
    s.addJson val
  s.add ']'

template `%`*(x: untyped): Json =
  ## Formats `x` directly into a `Json` string without an intermediate DOM:
  ##
  ##   ```nim
  ##   assert $(%{"x": 1}) == """{"x":1}"""
  ##   assert $(%{"a": %1, "b": %"hi"}) == """{"a":1,"b":"hi"}"""
  ##   assert &("""{"key":""", %[1, 2], "}") == """{"key":[1,2]}"""
  ##   ```
  ##
  ## Contract: `x` is appended via `addJson(res, x)`. `{"k": v}` (an array of
  ## `(string, V)` tuples) emits a JSON object, arrays and tuples emit JSON
  ## arrays, `Json` values embed verbatim, and any other type uses its `addJson`
  ## overload.
  var res = Json(newStringOfCap(64))
  res.addJson x
  res
