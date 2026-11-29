# A run-time range of a signed element type that crosses zero holds the same
# elements as the constant one; a reversed range is empty.
import std/syncio

type D8 = distinct int8

proc main =
  var a = -2'i8
  var b = 2'i8
  echo card({a..b}), " ", {a..b} == {-2'i8 .. 2'i8}, " ", card({b..a})
  var lo = low(int8)
  var hi = high(int8)
  echo card({lo..hi})
  var e = -300'i16
  var f = 300'i16
  echo card({e..f}), " ", {e..f} == {-300'i16 .. 300'i16}
  var da = D8(-2)
  var db = D8(2)
  echo card({da..db})
main()
