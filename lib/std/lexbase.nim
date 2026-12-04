#
#
#            Nim's Runtime Library
#        (c) Copyright 2009 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## This module implements a base object of a lexer with efficient buffer
## handling. Only at line endings checks are necessary if the buffer
## needs refilling.
##
## The design keeps a `'\0'` sentinel at `buf[sentinel]`, so the scanning hot
## loop can read `buf[pos]` without a bounds check and only has to test for the
## sentinel; refills happen lazily when a line ending is reached. That makes it
## a good streaming lexer base for memory-constrained / embedded use: the buffer
## stays a fixed size (it only grows for pathologically long lines) instead of
## slurping the whole input.
##
## This is a port of Nim's `std/lexbase` to Nimony. The JS/VM-only refill
## branches are dropped (Nimony has a single native target).

{.feature: "lenientnils".}
{.feature: "staticContracts".}

import std/[strutils, streams, assertions]

const
  EndOfFile* = '\0' ## end of file marker
  NewLines* = {'\c', '\L'}

# Buffer handling:
#  buf:
#  "Example Text\n ha!"   bufLen = 17
#   ^pos = 0     ^ sentinel = 12
#

func charAt*(buf: openArray[char]; pos: int): char {.inline.} =
  ## `buf[pos]`, or `EndOfFile` for a position outside `buf`. The lexers built
  ## on this module scan up to a sentinel; reading through `charAt` is what
  ## keeps a missing sentinel — a buffer that could not be allocated — from
  ## becoming a read past the end.
  result = EndOfFile
  if pos >= 0 and pos < buf.len: result = buf[pos]

type
  BaseLexer* = object of RootObj ## the base lexer. Inherit your lexer from
                                 ## this object.
    bufpos*: int                 ## the current position within the buffer
    buf*: string                 ## the buffer itself
    input: Stream                ## the input stream
    lineNumber*: int             ## the current line number
    sentinel: int
    lineStart: int               # index of last line start in buffer
    offsetBase*: int             # use `offsetBase + bufpos` to get the offset
    refillChars: set[char]
    ioError*: bool               ## Set when a stream read/close failed. The
                                 ## buffer is then treated as ended (EOF); the
                                 ## lexer never raises — IO trouble is collected
                                 ## here in state, like syntax errors upstream.

proc close*(L: var BaseLexer) =
  ## closes the base lexer. This closes `L`'s associated stream too.
  try: close(L.input)
  except: L.ioError = true

proc readChunk(L: var BaseLexer; lo, hi: int): int =
  ## Non-raising stream read into `L.buf[lo..hi]`. On IO failure records
  ## `L.ioError` and returns 0, so the buffer ends cleanly instead of unwinding.
  result = 0
  try:
    result = readDataStr(L.input, L.buf, lo .. hi)
  except:
    L.ioError = true

proc fillBuffer(L: var BaseLexer) =
  var
    charsRead, toCopy, s: int # all are in characters,
                              # not bytes (in case this
                              # is not the same)
    oldBufLen: int
  # we know here that pos == L.sentinel, but not if this proc
  # is called the first time by initBaseLexer()
  assert(L.sentinel <= L.buf.len - 1)
  toCopy = L.buf.len - (L.sentinel + 1)
  assert(toCopy >= 0)
  if toCopy > 0:
    # "moveMem" handles overlapping regions
    let p = beginStore(L.buf, L.buf.len)
    # nil: out of memory, `L.buf` is the short OOM marker; the length checks
    # below cope with a buffer of any size
    if p != nil:
      moveMem(p, addr p[L.sentinel + 1], toCopy)
      endStore(L.buf)
  charsRead = readChunk(L, toCopy, toCopy + L.sentinel)
  s = toCopy + charsRead
  if charsRead < L.sentinel + 1:
    # the end marker needs a slot; a buffer that could not be allocated has
    # none, and then the input ends at the last slot there is
    if s >= L.buf.len: s = L.buf.len - 1
    if s >= 0: L.buf[s] = EndOfFile # set end marker
    L.sentinel = s
  else:
    # compute sentinel:
    dec(s) # BUGFIX (valgrind)
    while true:
      if s >= L.buf.len: s = L.buf.len - 1
      while s >= 0 and L.buf[s] notin L.refillChars: dec(s)
      if s >= 0:
        # we found an appropriate character for a sentinel:
        L.sentinel = s
        break
      else:
        # rather than to give up here because the line is too long,
        # double the buffer's size and try again:
        oldBufLen = L.buf.len
        L.buf.setLen(L.buf.len * 2)
        charsRead = readChunk(L, oldBufLen, L.buf.len - 1)
        if charsRead < oldBufLen:
          var eof = oldBufLen + charsRead
          # `setLen` fails soft: the buffer may not have grown at all
          if eof >= L.buf.len: eof = L.buf.len - 1
          if eof >= 0: L.buf[eof] = EndOfFile
          L.sentinel = eof
          break
        s = L.buf.len - 1

proc fillBaseLexer(L: var BaseLexer, pos: Natural): Natural =
  assert(pos <= L.sentinel)
  if pos < L.sentinel:
    result = pos + 1 # nothing to do
  else:
    fillBuffer(L)
    L.offsetBase += pos
    L.bufpos = 0
    result = 0

proc handleCR*(L: var BaseLexer, pos: int): Natural {.
    requires: pos >= 0, ensures: L.lineStart == result.} =
  ## Call this if you scanned over `'\c'` in the buffer; it returns the
  ## position to continue the scanning from. `pos` must be the position
  ## of the `'\c'`. The returned position is recorded as `L.lineStart`.
  assert(pos < L.buf.len and charAt(L.buf, pos) == '\c')
  inc(L.lineNumber)
  result = fillBaseLexer(L, pos)
  if result < L.buf.len and charAt(L.buf, result) == '\L':
    result = fillBaseLexer(L, result)
  L.lineStart = result

proc handleLF*(L: var BaseLexer, pos: int): Natural {.
    requires: pos >= 0, ensures: L.lineStart == result.} =
  ## Call this if you scanned over `'\L'` in the buffer; it returns the
  ## position to continue the scanning from. `pos` must be the position
  ## of the `'\L'`. The returned position is recorded as `L.lineStart`.
  assert(pos < L.buf.len and charAt(L.buf, pos) == '\L')
  inc(L.lineNumber)
  result = fillBaseLexer(L, pos) #L.lastNL := result-1; // BUGFIX: was: result;
  L.lineStart = result

proc handleRefillChar*(L: var BaseLexer, pos: int): Natural {.
    requires: pos >= 0.} =
  ## Call this if a terminator character other than a new line is scanned
  ## at `pos`; it returns the position to continue the scanning from.
  assert(pos < L.buf.len and charAt(L.buf, pos) in L.refillChars)
  result = fillBaseLexer(L, pos) #L.lastNL := result-1; // BUGFIX: was: result;

proc handleRefill*(L: var BaseLexer, pos: int): int {.inline.} =
  ## The bounds-checked dispatcher for a lexer that reads through `charAt`:
  ## calls `handleCR`, `handleLF` or `handleRefillChar` for the character at
  ## `pos`. A position outside the buffer is returned unchanged: it does not
  ## advance, so a caller must not loop on it at such a position.
  result = pos
  if pos >= 0 and pos < L.buf.len:
    case charAt(L.buf, pos)
    of '\c': result = handleCR(L, pos)
    of '\L': result = handleLF(L, pos)
    else: result = handleRefillChar(L, pos)

func skipUtf8Bom(L: var BaseLexer) =
  if L.buf.len >= 3 and L.buf[0] == '\xEF' and L.buf[1] == '\xBB' and L.buf[2] == '\xBF':
    inc(L.bufpos, 3)
    inc(L.lineStart, 3)

proc open*(L: var BaseLexer, input: Stream, bufLen: int = 8192;
           refillChars: set[char] = NewLines) =
  ## inits the BaseLexer with a stream to read from.
  assert(bufLen > 0)
  assert(input != nil)
  L.input = input
  L.bufpos = 0
  L.offsetBase = 0
  L.refillChars = refillChars
  L.buf = newString(bufLen)
  L.sentinel = bufLen - 1
  L.lineStart = 0
  L.lineNumber = 1 # lines start at 1
  fillBuffer(L)
  skipUtf8Bom(L)

func getColNumber*(L: BaseLexer, pos: int): Natural =
  ## retrieves the current column.
  let d = pos - L.lineStart
  if d >= 0: result = d
  elif d != low(int): result = -d # not `abs`: `-low(int)` wraps to `low(int)`
  else: result = high(int)

func getCurrentLine*(L: BaseLexer, marker: bool = true): string =
  ## retrieves the current line.
  var i: int
  result = ""
  i = max(L.lineStart, 0)
  while i < L.buf.len and not (L.buf[i] in {'\c', '\L', EndOfFile}):
    add(result, L.buf[i])
    inc(i)
  add(result, "\n")
  if marker:
    add(result, spaces(getColNumber(L, L.bufpos)) & "^\n")
