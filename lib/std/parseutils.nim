## This module contains helpers for parsing tokens, numbers, integers, floats,
## identifiers, etc.

{.feature: "lenientnils".}
{.feature: "staticContracts".}

# TODO: Replace `quit` with exceptions when it is implemented
from std/syncio import quit
import std/[assertions]
import private/dec2flt

const
  Whitespace = {' ', '\t', '\v', '\r', '\l', '\f'}
  IdentChars = {'a'..'z', 'A'..'Z', '0'..'9', '_'}
  IdentStartChars = {'a'..'z', 'A'..'Z', '_'}
    ## copied from strutils

func toLower(c: char): char {.inline.} =
  result = if c >= 'A' and c <= 'Z': chr(ord(c)-ord('A')+ord('a')) else: c

func appendDigit[T: SomeInteger](output: var T; shift: int; digit: int) {.inline.} =
  ## Shifts `output` left by `shift` bits and adds `digit`. Nimony does not
  ## resolve arithmetic directly on a generic `T`, so the operation is done in
  ## `uint`; a `T` wider than `uint` (a 64-bit integer on a 32-bit target)
  ## uses `uint64` instead.
  when sizeof(T) > sizeof(uint):
    output = T(uint64(output) shl shift or uint64(digit))
  else:
    output = T(uint(output) shl shift or uint(digit))

func parseHex*[T: SomeInteger](s: openArray[char], number: var T, maxLen = 0): int =
  ## Parses a hexadecimal number and stores its value in ``number``.
  ##
  ## Returns the number of the parsed characters or 0 in case of an error.
  ## If error, the value of ``number`` is not changed.
  ##
  ## If ``maxLen == 0``, the parsing continues until the first non-hex character
  ## or to the end of the string. Otherwise, no more than ``maxLen`` characters
  ## are parsed starting from the ``start`` position.
  ##
  ## It does not check for overflow. If the value represented by the string is
  ## too big to fit into ``number``, only the value of last fitting characters
  ## will be stored in ``number`` without producing an error.
  runnableExamples:
    var num: int
    assert parseHex("4E_69_ED", num) == 8
    assert num == 5138925
    assert parseHex("X", num) == 0
    assert parseHex("#ABC", num) == 4
    var num8: int8
    assert parseHex("0x_4E_69_ED", num8) == 11
    assert num8 == 0xED'i8
    assert parseHex("0x_4E_69_ED", num8, 3, 2) == 2
    assert num8 == 0x4E'i8
    var num8u: uint8
    assert parseHex("0x_4E_69_ED", num8u) == 11
    assert num8u == 237
    var num64: int64
    assert parseHex("4E69ED4E69ED", num64) == 12
    assert num64 == 86216859871725
  result = 0
  var i = 0
  var output = T(0)
  var foundDigit = false
  let last = min(s.len, if maxLen == 0: s.len else: i + maxLen)
  if i + 1 < last and s[i] == '0' and (s[i+1] in {'x', 'X'}): inc(i, 2)
  elif i < last and s[i] == '#': inc(i)
  while i < last:
    case s[i]
    of '_': discard
    of '0'..'9':
      appendDigit(output, 4, ord(s[i]) - ord('0'))
      foundDigit = true
    of 'a'..'f':
      appendDigit(output, 4, ord(s[i]) - ord('a') + 10)
      foundDigit = true
    of 'A'..'F':
      appendDigit(output, 4, ord(s[i]) - ord('A') + 10)
      foundDigit = true
    else: break
    inc(i)
  if foundDigit:
    number = output
    result = i

func parseHex*[T: SomeInteger](s: string, number: var T, start = 0,
    maxLen = 0): int =
  ## Parses a hexadecimal number and stores its value in ``number``.
  ##
  ## Returns the number of the parsed characters or 0 in case of an error.
  ## If error, the value of ``number`` is not changed.
  ##
  ## If ``maxLen == 0``, the parsing continues until the first non-hex character
  ## or to the end of the string. Otherwise, no more than ``maxLen`` characters
  ## are parsed starting from the ``start`` position.
  ##
  ## It does not check for overflow. If the value represented by the string is
  ## too big to fit into ``number``, only the value of last fitting characters
  ## will be stored in ``number`` without producing an error.
  runnableExamples:
    var num: int
    assert parseHex("4E_69_ED", num) == 8
    assert num == 5138925
    assert parseHex("X", num) == 0
    assert parseHex("#ABC", num) == 4
    var num8: int8
    assert parseHex("0x_4E_69_ED", num8) == 11
    assert num8 == 0xED'i8
    assert parseHex("0x_4E_69_ED", num8, 3, 2) == 2
    assert num8 == 0x4E'i8
    var num8u: uint8
    assert parseHex("0x_4E_69_ED", num8u) == 11
    assert num8u == 237
    var num64: int64
    assert parseHex("4E69ED4E69ED", num64) == 12
    assert num64 == 86216859871725
  parseHex(s.toOpenArray(start, s.high), number, maxLen)

func parseBin*[T: SomeInteger](s: openArray[char], number: var T,
    maxLen = 0): int =
  ## Parses a binary number and stores its value in `number`.
  ##
  ## Returns the number of the parsed characters or 0 in case of an error.
  ## If error, the value of `number` is not changed.
  ##
  ## If `maxLen == 0`, parsing continues until the first non-binary character
  ## or the end of the string. Otherwise, no more than `maxLen` characters are
  ## parsed.
  ##
  ## It does not check for overflow. If the value represented by the string is
  ## too big to fit into `number`, only the value of the last fitting digits is
  ## stored in `number` without producing an error.
  var i = 0
  var output = T(0)
  var foundDigit = false
  let last = min(s.len, if maxLen == 0: s.len else: i + maxLen)
  if i + 1 < last and s[i] == '0' and s[i+1] in {'b', 'B'}: inc(i, 2)
  while i < last:
    case s[i]
    of '_': discard
    of '0'..'1':
      appendDigit(output, 1, ord(s[i]) - ord('0'))
      foundDigit = true
    else: break
    inc(i)
  if foundDigit:
    number = output
    result = i
  else:
    result = 0

func parseBin*[T: SomeInteger](s: string, number: var T, start = 0,
    maxLen = 0): int =
  ## Parses a binary number starting at `start` and stores it in `number`.
  ## See the `openArray` overload for the accepted syntax.
  parseBin(s.toOpenArray(start, s.high), number, maxLen)

func parseOct*[T: SomeInteger](s: openArray[char], number: var T,
    maxLen = 0): int =
  ## Parses an octal number and stores its value in `number`.
  ##
  ## Returns the number of the parsed characters or 0 in case of an error.
  ## If error, the value of `number` is not changed.
  ##
  ## If `maxLen == 0`, parsing continues until the first non-octal character
  ## or the end of the string. Otherwise, no more than `maxLen` characters are
  ## parsed.
  ##
  ## It does not check for overflow. If the value represented by the string is
  ## too big to fit into `number`, only the value of the last fitting digits is
  ## stored in `number` without producing an error.
  var i = 0
  var output = T(0)
  var foundDigit = false
  let last = min(s.len, if maxLen == 0: s.len else: i + maxLen)
  if i + 1 < last and s[i] == '0' and s[i+1] in {'o', 'O'}: inc(i, 2)
  while i < last:
    case s[i]
    of '_': discard
    of '0'..'7':
      appendDigit(output, 3, ord(s[i]) - ord('0'))
      foundDigit = true
    else: break
    inc(i)
  if foundDigit:
    number = output
    result = i
  else:
    result = 0

func parseOct*[T: SomeInteger](s: string, number: var T, start = 0,
    maxLen = 0): int =
  ## Parses an octal number starting at `start` and stores it in `number`.
  ## See the `openArray` overload for the accepted syntax.
  parseOct(s.toOpenArray(start, s.high), number, maxLen)

func parseIdent*(s: openArray[char], ident: var string): int =
  ## Parses an identifier and stores it in `ident`. Returns the number of
  ## parsed characters or 0 in case of an error. If there is an error, the
  ## value of `ident` is not changed.
  var i = 0
  if i < s.len and s[i] in IdentStartChars:
    inc(i)
    while i < s.len and s[i] in IdentChars: inc(i)
    ident.setLen 0
    var j = 0
    while j < i and j < s.len:
      ident.add s[j]
      inc(j)
    result = i
  else:
    result = 0

func parseIdent*(s: string, ident: var string, start = 0): int =
  ## Parses an identifier starting at `start` and stores it in `ident`.
  parseIdent(s.toOpenArray(start, s.high), ident)

func parseIdent*(s: openArray[char]): string =
  ## Parses an identifier and returns it, or an empty string on error.
  result = ""
  var i = 0
  if i < s.len and s[i] in IdentStartChars:
    inc(i)
    while i < s.len and s[i] in IdentChars: inc(i)
    var j = 0
    while j < i and j < s.len:
      result.add s[j]
      inc(j)

func parseIdent*(s: string, start = 0): string =
  ## Parses an identifier at `start` and returns it, or an empty string on
  ## error.
  parseIdent(s.toOpenArray(start, s.high))

func parseChar*(s: openArray[char], c: var char): int =
  ## Parses a single character, stores it in `c` and returns 1. Returns 0 at
  ## the end of the input and leaves `c` unchanged.
  if s.len > 0:
    c = s[0]
    result = 1
  else:
    result = 0

func parseChar*(s: string, c: var char, start = 0): int =
  ## Parses the character at `start` and stores it in `c`.
  if start >= 0 and start < s.len:
    c = s[start]
    result = 1
  else:
    result = 0

func skipWhitespace*(s: openArray[char]): int {.inline.} =
  ## Skips whitespace at the start of `s` and returns the number of skipped
  ## characters.
  result = 0
  while result < s.len and s[result] in Whitespace: inc(result)

func skipWhitespace*(s: string, start = 0): int {.inline.} =
  ## Skips whitespace starting at `start` and returns the number of skipped
  ## characters.
  skipWhitespace(s.toOpenArray(start, s.high))

func skip*(s, token: openArray[char]): int {.inline.} =
  ## Skips `token` at the start of `s`. Returns the length of `token` or 0
  ## when `s` does not start with `token`.
  result = 0
  while result < s.len and result < token.len and
      s[result] == token[result]:
    inc(result)
  if result != token.len: result = 0

func skip*(s, token: string, start = 0): int {.inline.} =
  ## Skips `token` at `start` in `s`.
  skip(s.toOpenArray(start, s.high), token)

func assignRange(token: var string; s: openArray[char]; first, last: int) =
  ## Replaces `token` with `s[first ..< last]`.
  token.setLen 0
  var i = first
  while i >= 0 and i < last and i < s.len:
    token.add s[i]
    inc(i)

func parseUntil*(s: openArray[char], token: var string,
    until: set[char]): int {.inline.} =
  ## Parses characters not in `until` and stores them in `token`. Returns the
  ## number of parsed characters.
  var i = 0
  while i < s.len and s[i] notin until: inc(i)
  assignRange(token, s, 0, i)
  result = i

func parseUntil*(s: openArray[char], token: var string,
    until: char): int {.inline.} =
  ## Parses characters up to `until` and stores them in `token`.
  var i = 0
  while i < s.len and s[i] != until: inc(i)
  assignRange(token, s, 0, i)
  result = i

func parseUntil*(s: openArray[char], token: var string,
    until: string): int {.inline.} =
  ## Parses characters up to the first occurrence of `until` and stores them
  ## in `token`.
  var i = 0
  while i < s.len:
    if until.len > 0 and s[i] == until[0]:
      var j = i + 1
      var u = 1
      while j < s.len and u < until.len and s[j] == until[u]:
        inc(j)
        inc(u)
      if u >= until.len: break
    inc(i)
  assignRange(token, s, 0, i)
  result = i

func parseUntil*(s: string, token: var string, until: set[char],
    start = 0): int {.inline.} =
  ## Parses characters not in `until` starting at `start`.
  parseUntil(s.toOpenArray(start, s.high), token, until)

func parseUntil*(s: string, token: var string, until: char,
    start = 0): int {.inline.} =
  ## Parses characters up to `until` starting at `start`.
  parseUntil(s.toOpenArray(start, s.high), token, until)

func parseUntil*(s: string, token: var string, until: string,
    start = 0): int {.inline.} =
  ## Parses characters up to the string `until` starting at `start`.
  parseUntil(s.toOpenArray(start, s.high), token, until)

func parseWhile*(s: openArray[char], token: var string,
    validChars: set[char]): int {.inline.} =
  ## Parses characters in `validChars` and stores them in `token`.
  var i = 0
  while i < s.len and s[i] in validChars: inc(i)
  result = i
  assignRange(token, s, 0, i)

func parseWhile*(s: string, token: var string, validChars: set[char],
    start = 0): int {.inline.} =
  ## Parses characters in `validChars` starting at `start`.
  parseWhile(s.toOpenArray(start, s.high), token, validChars)

func captureBetween*(s: openArray[char], first: char,
    second = '\0'): string =
  ## Finds the first occurrence of `first`, then returns everything from there
  ## up to `second` (if `second` is '\0', then `first` is used).
  let i = skipUntil(s, first) + 1
  result = ""
  if i <= s.len:  # `first` is absent: `i` is `s.len + 1`, past the end
    discard parseUntil(s.toOpenArray(i, s.high), result,
                       if second == '\0': first else: second)

func captureBetween*(s: string, first: char, second = '\0',
    start = 0): string =
  ## Finds the first occurrence of `first` starting at `start`, then returns
  ## everything from there up to `second` (if `second` is '\0', then `first`
  ## is used).
  captureBetween(s.toOpenArray(start, s.high), first, second)

func rawParseInt(s: openArray[char], b: var BiggestInt): int =
  ## On success returns the number of processed characters and stores the value
  ## in `b`. Returns 0 if `s` does not start with an integer. Returns a negative
  ## number `-n` if the first `n` characters form an integer literal whose value
  ## does not fit in `BiggestInt`; in that case `b` is left unchanged. The whole
  ## digit run is still consumed on overflow so the caller can skip past it.
  var
    sign: BiggestInt = -1
    i = 0
    res = BiggestInt(0)
    overflow = false
  if i < s.len:
    if s[i] == '+': inc(i)
    elif s[i] == '-':
      inc(i)
      sign = 1
  if i < s.len and s[i] in {'0'..'9'}:
    # `res * 10 - c` stays in range unless `res` is below `MinDiv10`, or
    # equal to it with a last digit above `MinLastDigit`.
    const MinDiv10 = low(BiggestInt) div 10
    const MinLastDigit = -(low(BiggestInt) mod 10)
    while i < s.len and s[i] in {'0'..'9'}:
      let c = ord(s[i]) - ord('0')
      if not overflow:
        if res > MinDiv10 or (res == MinDiv10 and c <= MinLastDigit):
          res = res * 10 - c
        else:
          overflow = true
      inc(i)
      while i < s.len and s[i] == '_': inc(i) # underscores are allowed and ignored
    if sign == -1 and res == low(BiggestInt):
      overflow = true
    if overflow:
      result = -i
    else:
      b = res * sign
      result = i
  else:
    result = 0

func parseBiggestInt*(s: openArray[char], number: var BiggestInt): int {.
  noSideEffect.} =
  ## Parses an integer and stores the value into `number`.
  ## Result is the number of processed chars, or 0 if there is no integer.
  ## If the parsed integer is out of the valid `BiggestInt` range the result is
  ## a **negative** number `-n` (where `n` chars form the out-of-range literal)
  ## and `number` is left unchanged, so the caller can detect the overflow and
  ## handle it instead of aborting.
  runnableExamples:
    var ret: BiggestInt
    assert parseBiggestInt("9223372036854775807", ret) == 19
    assert ret == 9223372036854775807
    assert parseBiggestInt("-2024_05_09", ret) == 11
    assert ret == -20240509
    # out of range: negative result, `ret` untouched
    assert parseBiggestInt("9223372036854775808", ret) == -19
    assert ret == -20240509
  var res = BiggestInt(0)
  # use 'res' so 'number' is only written on a successful, in-range parse:
  result = rawParseInt(s, res)
  if result > 0:
    number = res

func parseBiggestInt*(s: string, number: var BiggestInt, start = 0): int =
  ## Parses an integer starting at `start` and stores it in `number`.
  parseBiggestInt(s.toOpenArray(start, s.high), number)

func parseInt*(s: openArray[char], number: var int): int =
  ## Parses an integer and stores the value into `number`.
  ## Returns the number of processed chars, or 0 if there is no integer.
  ## An out-of-range literal yields a negative result and leaves `number`
  ## unchanged, matching `parseBiggestInt`.
  var res = BiggestInt(0)
  result = parseBiggestInt(s, res)
  if result > 0:
    when sizeof(int) < sizeof(BiggestInt):
      if res < BiggestInt(low(int)) or res > BiggestInt(high(int)):
        result = -result
      else:
        number = int(res)
    else:
      number = int(res)

func parseInt*(s: string, number: var int, start = 0): int =
  ## Parses an integer starting at `start` and stores it in `number`.
  parseInt(s.toOpenArray(start, s.high), number)

func parseSaturatedNatural*(s: openArray[char], b: var int): int =
  ## Parses a natural number into `b` without overflowing. `b` saturates at
  ## `high(int)` on overflow. The number of processed characters is returned.
  var i = 0
  if i < s.len and s[i] == '+': inc(i)
  if i < s.len and s[i] in {'0'..'9'}:
    b = 0
    while i < s.len and s[i] in {'0'..'9'}:
      let c = ord(s[i]) - ord('0')
      if b <= (high(int) - c) div 10:
        b = b * 10 + c
      else:
        b = high(int)
      inc(i)
      while i < s.len and s[i] == '_': inc(i)
    result = i
  else:
    result = 0

func parseSaturatedNatural*(s: string, b: var int, start = 0): int =
  ## Parses a natural number starting at `start`.
  parseSaturatedNatural(s.toOpenArray(start, s.high), b)

func rawParseUInt(s: openArray[char], b: var BiggestUInt): int =
  ## On success returns the number of processed characters and stores the value
  ## in `b`. Returns 0 if `s` does not start with an unsigned integer. Returns a
  ## negative number `-n` if the first `n` characters are out of the valid
  ## `BiggestUInt` range (including a leading `-` before digits); in that case
  ## `b` is left unchanged.
  var
    res = 0.BiggestUInt
    i = 0
    overflow = false
  if i < s.len - 1 and s[i] == '-' and s[i + 1] in {'0'..'9'}:
    # a negative value is out of range for an unsigned integer
    overflow = true
    inc(i)
  if i < s.len and s[i] == '+': inc(i) # Allow
  if i < s.len and s[i] in {'0'..'9'}:
    while i < s.len and s[i] in {'0'..'9'}:
      if not overflow:
        if res > BiggestUInt.high div 10: # Highest value that you can multiply 10 without overflow
          overflow = true
        else:
          res = res * 10
          let prev = res
          inc res, (ord(s[i]) - ord('0')).BiggestUInt
          if prev > res:
            overflow = true
      inc(i)
      while i < s.len and s[i] == '_': inc(i) # underscores are allowed and ignored
    if overflow:
      result = -i
    else:
      b = res
      result = i
  else:
    result = 0

func parseBiggestUInt*(s: openArray[char], number: var BiggestUInt): int {.
  noSideEffect.} =
  ## Parses an unsigned integer and stores the value into `number`.
  ## Result is the number of processed chars, or 0 if there is no integer.
  ## If the parsed integer is out of the valid `BiggestUInt` range (including a
  ## leading `-`) the result is a **negative** number `-n` and `number` is left
  ## unchanged, so the caller can detect the overflow instead of aborting.
  runnableExamples:
    var ret: BiggestUInt
    assert parseBiggestUInt("12", ret) == 2
    assert ret == 12
    assert parseBiggestUInt("1111111111111111111", ret) == 19
    assert ret == 1111111111111111111'u64
  var res = BiggestUInt(0)
  # use 'res' so 'number' is only written on a successful, in-range parse:
  result = rawParseUInt(s, res)
  if result > 0:
    number = res

func parseBiggestUInt*(s: string, number: var BiggestUInt, start = 0): int =
  ## Parses an unsigned integer starting at `start` and stores it in `number`.
  parseBiggestUInt(s.toOpenArray(start, s.high), number)

func parseUInt*(s: openArray[char], number: var uint): int =
  ## Parses an unsigned integer and stores it in `number`. An out-of-range
  ## literal yields a negative result and leaves `number` unchanged.
  var res = BiggestUInt(0)
  result = parseBiggestUInt(s, res)
  if result > 0:
    when sizeof(uint) < sizeof(BiggestUInt):
      if res > BiggestUInt(high(uint)):
        result = -result
      else:
        number = uint(res)
    else:
      number = uint(res)

func parseUInt*(s: string, number: var uint, start = 0): int =
  ## Parses an unsigned integer starting at `start` and stores it in `number`.
  parseUInt(s.toOpenArray(start, s.high), number)

# Float parsing is `private/dec2flt`, a port of Rust's `core::num::dec2flt`:
# Clinger's fast path, then Eisel–Lemire, then an exact big-decimal fallback.
# It is correctly rounded (to nearest, ties to even) for float32 and float64
# alike and needs no `strtod`, so a float reads the same on every backend,
# including the libc-free ones.

func parseFloat*(s: openArray[char]; number: var float64): int =
  ## Parses a float and stores the value into `number`, correctly rounded.
  ## Accepts `[sign] digits ['.' digits] [('e'|'E') [sign] digits]` (either
  ## side of the `.` may be empty, not both), as well as `nan`, `inf` and
  ## `infinity` in any case. Underscores after a digit are allowed and
  ## ignored, as in `1_000.5`. Returns the number of processed chars, or 0
  ## (leaving `number` unchanged) if `s` does not start with a float. An `e`
  ## without digits after it is not part of the number.
  runnableExamples:
    var x = 0.0
    doAssert parseFloat("1.5e3 m", x) == 5
    doAssert x == 1500.0
    doAssert parseFloat("1_000.25", x) == 8
    doAssert x == 1000.25
  result = parseFloat64(s, number)

func parseFloat*(s: openArray[char]; number: var float32): int =
  ## Like `parseFloat` for `float64`, but rounds directly to `float32`. Parsing
  ## a `float64` and converting it would round twice and can be off by one ulp.
  runnableExamples:
    var x = 0.0'f32
    doAssert parseFloat("16777217", x) == 8
    doAssert x == 16777216.0'f32
  result = parseFloat32(s, number)

func parseBiggestFloat*(s: openArray[char]; number: var BiggestFloat): int =
  ## Parses a float and stores the value into `number`.
  ## Result is the number of processed chars or 0 if a parsing error
  ## occurred. See `parseFloat` for the accepted syntax.
  result = parseFloat64(s, number)

func parseFloat*(s: string; number: var float64; start = 0): int =
  ## Parses a float starting at `start` and stores it in `number`.
  parseFloat(s.toOpenArray(start, s.high), number)

func parseFloat*(s: string; number: var float32; start = 0): int =
  ## Parses a float32 starting at `start` and stores it in `number`.
  parseFloat(s.toOpenArray(start, s.high), number)

func parseBiggestFloat*(s: string; number: var BiggestFloat; start = 0): int =
  ## Parses a float starting at `start` and stores it in `number`.
  parseBiggestFloat(s.toOpenArray(start, s.high), number)

func findChar(s: string; c: char): int =
  var i = 0
  while i < s.len and s[i] != c: inc(i)
  if i < s.len: i else: -1

func sliceOpen(s: openArray[char]; first, last: int): string =
  result = ""
  var i = first
  while i >= 0 and i <= last and i < s.len:
    result.add s[i]
    inc(i)

func parseSize*(s: openArray[char], size: var int64,
    alwaysBin = false): int =
  ## Parses a size qualified by binary or metric units into `size`.
  ## The result is the number of processed characters or 0 on a parse error.
  ## Trailing garbage such as `/s` in `1k/s` is allowed.
  const
    prefix = "bkmgtpezy"
    scaleM = [1.0, 1e3, 1e6, 1e9, 1e12, 1e15, 1e18, 1e21, 1e24]
    scaleB = [1.0, 1024.0, 1048576.0, 1073741824.0,
              1099511627776.0, 1125899906842624.0,
              1152921504606846976.0, 1.180591620717411303424e21,
              1.208925819614629174706176e24]
  var number = 0.0
  var scale = 1.0
  result = parseFloat(s, number)
  if number < 0:
    result = 0
  if result > 0:
    let start = result
    while result < s.len and s[result] in Whitespace:
      inc(result)
    if result < s.len:
      let si = findChar(prefix, toLower(s[result]))
      if si >= 0 and si < scaleM.len:
        inc(result)
        scale = if alwaysBin: scaleB[si] else: scaleM[si]
        if result < s.len and s[result] == 'i':
          scale = scaleB[si]
          inc(result)
        if result < s.len and toLower(s[result]) == 'b':
          inc(result)
    else:
      result = start
    let sizeF = number * scale + 0.5
    size = if sizeF > 9223372036854774784.0: int64.high else: int64(sizeF)

type
  InterpolatedKind* = enum
    ikStr, ikDollar, ikVar, ikExpr

iterator interpolatedFragments*(s: openArray[char]):
    tuple[kind: InterpolatedKind, value: string] {.raises.} =
  ## Tokenizes an interpolated string into literal, variable, expression, and
  ## escaped-dollar fragments. Raises `ValueError` for malformed interpolation.
  var i = 0
  while true:
    var j = i
    var kind = ikStr
    if j >= 0 and j < s.len and s[j] == '$':
      if j + 1 >= 0 and j + 1 < s.len and s[j + 1] == '{':
        inc(j, 2)
        var nesting = 0
        block curlies:
          while j >= 0 and j < s.len:
            case s[j]
            of '{': inc(nesting)
            of '}':
              if nesting == 0:
                inc(j)
                break curlies
              dec(nesting)
            else: discard
            inc(j)
          raise ValueError
        inc(i, 2)
        kind = ikExpr
      elif j + 1 >= 0 and j + 1 < s.len and s[j + 1] in IdentStartChars:
        inc(j, 2)
        while j >= 0 and j < s.len and s[j] in IdentChars: inc(j)
        inc(i)
        kind = ikVar
      elif j + 1 >= 0 and j + 1 < s.len and s[j + 1] == '$':
        inc(j, 2)
        inc(i)
        kind = ikDollar
      else:
        raise ValueError
    else:
      while j >= 0 and j < s.len and s[j] != '$': inc(j)
    if j > i:
      let last = if kind == ikExpr: j - 2 else: j - 1
      yield (kind, sliceOpen(s, i, last))
    else:
      break
    i = j

iterator interpolatedFragments*(s: string):
    tuple[kind: InterpolatedKind, value: string] {.raises.} =
  ## Tokenizes an interpolated string into fragments. Raises `ValueError` for
  ## malformed interpolation.
  for x in interpolatedFragments(s.toOpenArray(0, s.high)):
    yield x

func skipIgnoreCase*(s, token: openArray[char]): int =
  ## Same as `skip` but case is ignored for token matching.
  runnableExamples:
    doAssert skipIgnoreCase("CAPlow", "CAP", 0) == 3
    doAssert skipIgnoreCase("CAPlow", "cap", 0) == 3
  result = 0
  while result < s.len and result < token.len and
      toLower(s[result]) == toLower(token[result]): inc(result)
  if result != token.len: result = 0

func skipIgnoreCase*(s, token: string, start = 0): int =
  ## Same as `skip` but case is ignored for token matching.
  skipIgnoreCase(s.toOpenArray(start, s.high), token)

func skipUntil*(s: openArray[char], until: set[char]): int {.inline.} =
  ## Skips all characters until one char from the set `until` is found
  ## or the end is reached.
  ## Returns number of characters skipped.
  result = 0
  while result < s.len and s[result] notin until: inc(result)

func skipUntil*(s: openArray[char], until: char): int {.inline.} =
  ## Skips all characters until the char `until` is found or the end is reached.
  ## Returns number of characters skipped.
  result = 0
  while result < s.len and s[result] != until: inc(result)

func skipUntil*(s: string, until: set[char], start = 0): int {.inline.} =
  ## Skips all characters until one char from the set `until` is found
  ## or the end is reached.
  ## Returns number of characters skipped.
  skipUntil(s.toOpenArray(start, s.high), until)

func skipUntil*(s: string, until: char, start = 0): int {.inline.} =
  ## Skips all characters until the char `until` is found or the end is reached.
  ## Returns number of characters skipped.
  skipUntil(s.toOpenArray(start, s.high), until)

func skipWhile*(s: openArray[char], toSkip: set[char]): int {.inline.} =
  ## Skips all characters while one char from the set `toSkip` is found.
  ## Returns number of characters skipped.
  result = 0
  while result < s.len and s[result] in toSkip: inc(result)

func skipWhile*(s: string, toSkip: set[char], start = 0): int {.inline.} =
  ## Skips all characters while one char from the set `toSkip` is found.
  ## Returns number of characters skipped.
  skipWhile(s.toOpenArray(start, s.high), toSkip)
