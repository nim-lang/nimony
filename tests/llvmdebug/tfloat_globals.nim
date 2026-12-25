# Global literals must have the precision of the destination, also inside an object.
import std/syncio

var x = 0.1'f32
echo cast[uint32](x)

type Box = object
  value: float32
var b = Box(value: 0.1'f32)
echo b.value == x

var pos = Inf
var neg = NegInf
var nanVal = NaN
echo pos > 0.0, ":", neg < 0.0, ":", nanVal != nanVal
