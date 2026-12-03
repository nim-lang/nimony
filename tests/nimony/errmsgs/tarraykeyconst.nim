# an array constructor key must be a compile-time constant
import deps/mkeyvar
var r = 7
r = 1
let k = 3
let a = [r: "a", 8: "b"]
let b = [undefinedXyz: "a", 4: "b"]
let c = [(block: r): "a", 8: "b"]
let d = [(block: k): "a", 4: "b"]
let e = [(block: g): "a", 8: "b"]
type R = range[2..5]
let f = [R(7): "a", R(3): "b"]
proc p(x: int) =
  var v = 7
  let lv = [(block: v): "a", 8: "b"]
  let lp = [(block: x): "a", 8: "b"]
