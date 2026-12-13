var x = 1
var y = 2
x = y
var z = x

const a = 1
var m = a

let s = x
let n = 3

proc foo =
  var m {.used.} = a
  let g {.used.} = x
  const s {.used.} = a

foo()

{.feature: "assumeSync".}  # test program: globals shared freely
