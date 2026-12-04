
import std / [syncio]

var a: array[5'u8..4'u8, int]
var i = 5'u8
a[i] = 7
echo a[i]
