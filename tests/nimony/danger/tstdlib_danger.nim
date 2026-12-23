# `-d:danger` compiles `assert` out: the stdlib must not need it for a proof.
import std/[lexbase, streams, syncio, critbits]

var L = default(BaseLexer)
open(L, newStringStream("a\nb"), 16)
var pos = 1
if L.buf[pos] == '\L': pos = handleLF(L, pos)
echo L.lineNumber, " ", L.buf[pos]
close(L)

var t: CritBitTree[void]
t.incl "ab"
t.incl "ac"
echo t.len
