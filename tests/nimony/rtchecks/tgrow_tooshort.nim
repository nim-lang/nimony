# #3593: `grow` below the length used to truncate the seq without destroying
# the dropped elements.

var newLen = 1
var s = @["a", "b", "c"]
s.grow(newLen, "x")
