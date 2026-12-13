type A = enum red, green
type B = enum blue, red
template t(): untyped = red
let x = t()
