# `Scale[2.5]` is not `Scale[0.5]`.
type Scale[N: static[float]] = object
proc half(s: Scale[0.5]) = discard
var d: Scale[2.5]
half(d)
