import std/[assertions, strscans, strutils, syncio]

proc twoDigits(input: string; x: var int; start: int): int =
  if start + 1 < input.len and input[start] == '0' and input[start + 1] == '0':
    result = 2
    x = 13
  else:
    result = 0

proc someSep(input: string; start: int;
             seps: set[char] = {';', ',', '-', '.'}): int =
  result = 0
  while start + result < input.len and input[start + result] in seps:
    inc result

proc demangle(s: string; res: var string; start: int): int =
  result = 0
  while result + start < s.len and s[result + start] in {'_', '@'}:
    inc result
  res = ""
  while result + start < s.len and s[result + start] > ' ' and
      s[result + start] != '_':
    res.add s[result + start]
    inc result
  while result + start < s.len and s[result + start] > ' ':
    inc result

proc isA(input: string; start: int): bool =
  start < input.len and input[start] == 'a'

proc takeDigits(input: string; start: int): int =
  result = 0
  while start + result < input.len and input[start + result] in {'0'..'9'}:
    inc result

block: # scanf directives
  var b = 0
  var o = 0
  var i = 0
  var h = 0
  var f = 0.0
  var c = '\0'
  var w = ""
  var rest = ""
  assert scanf("0b101 0o17 -42 0x2a 1.5 x word|tail", "$b $o $i $h $f $c $w$+",
               b, o, i, h, f, c, w, rest)
  assert b == 5
  assert o == 15
  assert i == -42
  assert h == 42
  assert f == 1.5
  assert c == 'x'
  assert w == "word"
  assert rest == "|tail"

  var year = 0
  var month = 0
  var day = 0
  assert scanf("2026-12-01", "$i-$i-$i", year, month, day)
  assert year == 2026
  assert month == 12
  assert day == 1

  var key = ""
  var val = ""
  var intVal = 0
  var floatVal = 0.0
  assert scanf("abc:: xyz 89  33.25", "$w$s::$s$w$s$i  $f",
               key, val, intVal, floatVal)
  assert key == "abc"
  assert val == "xyz"
  assert intVal == 89
  assert floatVal == 33.25

  assert not scanf("$abc", "$$$i", intVal)
  assert scanf("$1234", "$$$i", intVal)

  assert scanf(";.--Breakpoint00 [output]",
               "$[someSep]Breakpoint${twoDigits}$[someSep({';','.','-'})] [$+]$.",
               intVal, key)
  assert intVal == 13
  assert key == "output"

block: # issue 15064, $+ followed by another directive
  var nick = ""
  var msg = ""
  assert scanf("<abcd> a", "<$+> $+", nick, msg)
  assert nick == "abcd"
  assert msg == "a"

  nick = ""
  msg = ""
  assert not scanf("<abcd> ", "<$+> $+", nick, msg)

  nick = ""
  msg = ""
  assert scanf("<abcd> ", "<$+> $*", nick, msg)
  assert nick == "abcd"
  assert msg == ""

block: # scanp basic operators
  var idx = 0
  assert scanp("foo", idx, 'f', 'o', ~'a')
  idx = 0
  assert not scanp("foo", idx, 'f', 'o', ~'o')
  idx = 0
  assert not scanp("foox", idx, 'f', 'o', ~'o')
  idx = 0
  assert scanp("foox", idx, 'f', 'o', ~'a')

  idx = 0
  assert scanp("foo", idx, 'f', 'o', 'o', ?'o')
  idx = 0
  assert scanp("foo", idx, ('f', 'o', 'o'))
  idx = 0
  assert not scanp("bc", idx, ~(?'b', 'c'))
  idx = 0
  assert not scanp("c", idx, ~(?'b', 'c'))
  idx = 0
  assert scanp("b", idx, ~(?'b', 'c'))
  idx = 0
  assert not scanp("", idx, ~())
  idx = 0
  assert scanp("ab", idx, 'a', (), 'b')

block: # scanp actions, repetitions, separators, and predicates
  let text = "foo;bar;baz;"
  var idx = 0
  assert scanp(text, idx, +(~{';', '\0'} -> (discard $_)), ';')
  assert scanp(text, idx, +(~{';', '\0'} -> (discard $_)), ';')
  assert scanp(text, idx, +(~{';', '\0'} -> (discard $_)), ';')
  assert not scanp(text, idx, +(~{';', '\0'} -> (discard $_)), ';')

  var word = ""
  idx = 0
  assert scanp("hello world", idx, +{'a'..'z'} -> word.add($_))
  assert word == "hello"
  assert idx == 5

  const digits = {'0'..'9'}
  var year = 0
  idx = 0
  assert scanp("201655-8-9", idx,
               `digits`{4, 6} -> (year = year * 10 + ord($_) - ord('0')),
               "-8", "-9")
  assert year == 201655

  idx = 0
  assert scanp("aaaa", idx, 'a'{4})
  assert idx == 4
  idx = 0
  assert not scanp("aaa", idx, 'a'{4})

  idx = 0
  assert scanp("a,a,a", idx, 'a' ^* ',')
  assert idx == 5
  idx = 0
  assert scanp("", idx, 'a' ^* ',')
  assert idx == 0
  idx = 0
  assert scanp("a,a", idx, 'a' ^+ ',')
  assert idx == 3
  idx = 0
  assert scanp("aa", idx, 'a' ^+ ',')
  assert idx == 1

  var predIdx = 0
  assert scanp("abc", predIdx, pred isA($input, $index))
  assert predIdx == 0

  idx = 0
  var parsed = 0
  assert scanp("12x", idx, takeDigits as n, 'x' -> (parsed = n))
  assert parsed == 2
  assert idx == 3

block: # user proc with $input and $index, plus quoted sets
  const
    digits = {'0'..'9'}
    hexdigits = digits + {'a'..'f', 'A'..'F'}
    whites = {' ', '\t', '\C', '\L'}
  var idx = 0
  var name = ""
  var info = ""
  assert scanp("  #0  0x1f in foo (x=1) at file.nim:12", idx,
               *`whites`, '#', *`digits`, +`whites`, ?("0x", *`hexdigits`, " in "),
               demangle($input, name, $index), *`whites`, '(', * ~')', ')',
               *`whites`, "at ", +(~{'\C', '\L'} -> info.add($_)))
  assert name == "foo"
  assert info == "file.nim:12"

block: # parse /etc/passwd line by line
  proc parsePasswd(content: string): seq[string] =
    result = @[]
    var idx = 0
    while true:
      var entry = ""
      if scanp(content, idx, +(~{'\L', '\0'} -> entry.add($_)), '\L'):
        result.add entry
      else:
        break

  const etcPasswd = """root:x:0:0:root:/root:/bin/bash
daemon:x:1:1:daemon:/usr/sbin:/bin/sh
bin:x:2:2:bin:/bin:/bin/sh
sys:x:3:3:sys:/dev:/bin/sh
nobody:x:65534:65534:nobody:/nonexistent:/bin/sh
messagebus:x:103:107::/var/run/dbus:/bin/false
"""
  const expected = @[
    "root:x:0:0:root:/root:/bin/bash",
    "daemon:x:1:1:daemon:/usr/sbin:/bin/sh",
    "bin:x:2:2:bin:/bin:/bin/sh",
    "sys:x:3:3:sys:/dev:/bin/sh",
    "nobody:x:65534:65534:nobody:/nonexistent:/bin/sh",
    "messagebus:x:103:107::/var/run/dbus:/bin/false"
  ]
  assert parsePasswd(etcPasswd) == expected

block: # scanTuple standard types and named tuple result
  let input = """1-3 s: abc
15-18 9: def
15-18 A: ghi
15-18 _: jkl
"""
  type
    ScanRetType = tuple
      success: bool
      lo: int
      hi: int
      ch: char
      word: string

  var count = 0
  for line in input.splitLines:
    let ret: ScanRetType = scanTuple(line, "$i-$i $c: $w")
    if ret.success:
      inc count
  assert count == 4

  let (ok, key, val, intVal, floatVal) =
    scanTuple("abc:: xyz 89  33.25", "$w$s::$s$w$s$i  $f")
  assert ok
  assert key == "abc"
  assert val == "xyz"
  assert intVal == 89
  assert floatVal == 33.25

  let (ok2, binVal, octVal, hexVal) =
    scanTuple("0b0101 0o1234 0xabcd", "$b$s$o$s$h")
  assert ok2
  assert binVal == 0b0101
  assert octVal == 0o1234
  assert hexVal == 0xabcd

  var (failed, _) = scanTuple("$abc", "$$$i")
  assert not failed
  let (succeeded, _) = block: scanTuple("$1234", "$$$i")
  assert succeeded

block: # scanTuple with user matchers
  let (ok, intVal, key) = scanTuple(";.--Breakpoint00 [output]",
    "$[someSep]Breakpoint${twoDigits}$[someSep({';','.','-'})] [$+]$.",
    int)
  assert ok
  assert intVal == 13
  assert key == "output"

block: # GDB backtrace parsing, exercises nested repetition and placeholders
  proc parseGDB(resp: string): seq[string] =
    const
      digits = {'0'..'9'}
      hexdigits = digits + {'a'..'f', 'A'..'F'}
      whites = {' ', '\t', '\C', '\L'}
    result = @[]
    var idx = 0
    while true:
      var prc = ""
      var info = ""
      if scanp(resp, idx, *`whites`, '#', *`digits`, +`whites`,
               ?("0x", *`hexdigits`, " in "),
               demangle($input, prc, $index), *`whites`, '(', * ~')', ')',
               *`whites`, "at ", +(~{'\C', '\L'} -> info.add($_))):
        result.add prc & " " & info
      else:
        break

  const gdbOut = """
    #0  @foo_96013_1208911747@8 (x0=...)
        at c:/users/anwender/projects/nim/temp.nim:11
    #1  0x00417754 in tempInit000 () at c:/users/anwender/projects/nim/temp.nim:13
    #2  0x0041768d in NimMainInner ()
        at c:/users/anwender/projects/nim/lib/system.nim:2605
    #3  0x004176b1 in NimMain ()
        at c:/users/anwender/projects/nim/lib/system.nim:2613
    #4  0x004176db in main (argc=1, args=0x712cc8, env=0x711ca8)
        at c:/users/anwender/projects/nim/lib/system.nim:2620"""
  const expected = @[
    "foo c:/users/anwender/projects/nim/temp.nim:11",
    "tempInit000 c:/users/anwender/projects/nim/temp.nim:13",
    "NimMainInner c:/users/anwender/projects/nim/lib/system.nim:2605",
    "NimMain c:/users/anwender/projects/nim/lib/system.nim:2613",
    "main c:/users/anwender/projects/nim/lib/system.nim:2620"
  ]
  assert parseGDB(gdbOut) == expected

echo "strscans: OK"
