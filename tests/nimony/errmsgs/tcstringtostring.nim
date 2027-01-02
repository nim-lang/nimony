# A `cstring` does not convert to `string`, also not through distinct types.
# `$` makes a string of it.
type
  DS = distinct string
  DC = distinct cstring

let c = cstring"abc"
let dc = DC(c)

let ok1 = $c
let ok2 = DS($c)
let ok3 = $cstring(dc)
let ok4 = string(ok2)
let ok5 = cstring(c)

let bad1 = string(c)
let bad2 = DS(c)
let bad3 = string(dc)
let bad4 = DS(dc)
let bad5 = string(cstring"abc")
const bad6 = DS(cstring"abc")

proc conv[T](x: T): string = string(x)
let ok6 = conv("abc")
let bad7 = conv(c)

proc guarded(d: cstring): string =
  when compiles(string(d)):
    result = 1 # not reached, `compiles` sees the mismatch
  else:
    result = $d
let ok7 = guarded("abc")
