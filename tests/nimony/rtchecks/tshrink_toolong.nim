# #3593: `shrink` past the length used to grow `len` over memory that was
# never allocated, and `s[5]` then read through nil.

var newLen = 10
var s: seq[int] = @[]
s.shrink(newLen)
