#
#
#            Nim's Runtime Library
#        (c) Copyright 2024 Nim contributors
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## Base64 encoder/decoder (RFC 4648).
##
## `encode` produces standard base64 by default, or the URL- and
## filename-safe alphabet (`-`/`_` instead of `+`/`/`) when `safe = true`.
## `decode` accepts either alphabet and ignores `=` padding and whitespace.
##
## `encodeUrlSafe` and `decodeUrlSafe` are the strict, canonical URL-safe
## pair: no padding by default, no whitespace, no standard alphabet and no
## non-zero trailing bits. Use them for protocols that need one exact spelling,
## such as JOSE/JWT.

{.feature: "staticContracts".}

const
  cb64: array[64, char] = [
    'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L', 'M',
    'N', 'O', 'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z',
    'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm',
    'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x', 'y', 'z',
    '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '+', '/']
  cb64safe: array[64, char] = [
    'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L', 'M',
    'N', 'O', 'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z',
    'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm',
    'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x', 'y', 'z',
    '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '-', '_']

func encode[T: byte|char](s: openArray[T]; alphabet: array[64, char]): string =
  result = ""
  let n = s.len
  var i = 0
  while i <= n - 3:
    let a = ord(s[i])
    let b = ord(s[i + 1])
    let c = ord(s[i + 2])
    result.add alphabet[(a shr 2) and 63]
    result.add alphabet[((a shl 4) or (b shr 4)) and 63]
    result.add alphabet[((b shl 2) or (c shr 6)) and 63]
    result.add alphabet[c and 63]
    i += 3
  if i == n - 1:
    let a = ord(s[i])
    result.add alphabet[(a shr 2) and 63]
    result.add alphabet[(a shl 4) and 63]
    result.add '='
    result.add '='
  elif i == n - 2:
    let a = ord(s[i])
    let b = ord(s[i + 1])
    result.add alphabet[(a shr 2) and 63]
    result.add alphabet[((a shl 4) or (b shr 4)) and 63]
    result.add alphabet[(b shl 2) and 63]
    result.add '='

func encode*[T: byte|char](s: openArray[T]; safe = false): string =
  ## Encodes `s` (a sequence of `char`s or `byte`s) to a base64 string.
  runnableExamples:
    assert encode("foo") == "Zm9v"
    assert encode("foob") == "Zm9vYg=="
  result = if safe: encode(s, cb64safe) else: encode(s, cb64)

func encodeMime*(s: string; lineLen = 75; newLine = "\r\n"; safe = false): string =
  ## Encodes `s` to base64 (RFC 2045 MIME): the output is wrapped into lines of
  ## at most `lineLen` characters, separated by `newLine`.
  runnableExamples:
    assert encodeMime("foobar", lineLen = 4) == "Zm9v\r\nYmFy"
  let e = encode(s, safe)
  result = ""
  var i = 0
  while i < e.len:
    if i > 0: result.add newLine
    var j = 0
    while j < lineLen and i < e.len:
      result.add e[i]
      inc i
      inc j

func decodeByte(c: char): int =
  ## Maps a base64 character to its 6-bit value, or -1 for padding/whitespace/
  ## invalid input. Accepts both the standard (`+`/`/`) and URL-safe (`-`/`_`)
  ## alphabets.
  case c
  of 'A'..'Z': ord(c) - ord('A')
  of 'a'..'z': ord(c) - ord('a') + 26
  of '0'..'9': ord(c) - ord('0') + 52
  of '+', '-': 62
  of '/', '_': 63
  else: -1

func decode*(s: string): string =
  ## Decodes a base64 string (standard or URL-safe) back to the original bytes.
  ## `=` padding and any whitespace/invalid characters are ignored.
  runnableExamples:
    assert decode("Zm9v") == "foo"
    assert decode("Zm9vYg==") == "foob"
  result = ""
  var buf = 0
  var bits = 0
  for i in 0 ..< s.len:
    let v = decodeByte(s[i])
    if v < 0: continue
    buf = (buf shl 6) or v
    bits += 6
    if bits >= 8:
      bits -= 8
      result.add char((buf shr bits) and 0xFF)

func decodeUrlSafeChar(c: char): int =
  ## Maps one URL-safe base64 character to its 6-bit value. Unlike
  ## `decodeByte`, the standard alphabet and padding are not accepted.
  case c
  of 'A'..'Z': ord(c) - ord('A')
  of 'a'..'z': ord(c) - ord('a') + 26
  of '0'..'9': ord(c) - ord('0') + 52
  of '-': 62
  of '_': 63
  else: -1

func encodeUrlSafe*[T: byte|char](s: openArray[T]; pad = false): string =
  ## Encodes `s` with the URL- and filename-safe base64 alphabet.
  ##
  ## Padding is omitted by default, which is what JOSE/JWT uses. Pass
  ## `pad = true` for the padded RFC 4648 form.
  runnableExamples:
    assert encodeUrlSafe("foo") == "Zm9v"
    assert encodeUrlSafe("f") == "Zg"
    assert encodeUrlSafe("f", pad = true) == "Zg=="
  result = encode(s, cb64safe)
  if not pad:
    while result.len > 0 and result[result.len - 1] == '=':
      result.setLen(result.len - 1)

func decodeUrlSafe*(s: string; dest: var string; pad = false): bool =
  ## Decodes URL-safe base64 into `dest`.
  ##
  ## This is the strict, canonical decoder: it accepts only the URL-safe
  ## alphabet, rejects whitespace, the standard alphabet and invalid
  ## characters, and rejects non-zero trailing bits. With `pad = false`
  ## (the default) it rejects `=` entirely; with `pad = true` it accepts
  ## exactly the padding RFC 4648 requires.
  ##
  ## Returns `false` and clears `dest` on any error. It does not raise, so
  ## callers can map the failure into their own error type.
  runnableExamples:
    var decoded = ""
    assert decodeUrlSafe("Zm9v", decoded)
    assert decoded == "foo"
    assert decodeUrlSafe("Zg", decoded)
    assert decoded == "f"
    assert not decodeUrlSafe("Zg==", decoded)
    assert decodeUrlSafe("Zg==", decoded, pad = true)
    assert decoded == "f"
  dest = ""
  var n = s.len
  if pad:
    var padCount = 0
    while n > 0 and s[n - 1] == '=':
      inc padCount
      dec n
    if padCount > 2: return false
    let rem = n mod 4
    if rem == 0:
      if padCount != 0: return false
    elif rem == 2:
      if padCount != 2: return false
    elif rem == 3:
      if padCount != 1: return false
    else:
      return false
  elif n mod 4 == 1:
    return false
  var buf = 0
  var bits = 0
  var i = 0
  while i < n:
    let v = decodeUrlSafeChar(s[i])
    if v < 0:
      dest = ""
      return false
    buf = (buf shl 6) or v
    bits += 6
    if bits >= 8:
      bits -= 8
      dest.add char((buf shr bits) and 0xFF)
    inc i
  if bits > 0:
    let mask = (1 shl bits) - 1
    if (buf and mask) != 0:
      dest = ""
      return false
  result = true
