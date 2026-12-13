# A `var T` or `lent T` result makes the first parameter pass-by-reference
# (#3187), so the location the routine returns is the caller's storage: a
# write through it reaches the caller and a read sees the caller's value,
# whatever the parameter's size. A `var T` result cannot borrow from a plain
# value (`int`, `array[1, int]`, ...) though, see `tvarresult_byref_errors`.
import std/syncio

func first(x: openArray[int]): var int = x[0]
func firstC(x: openArray[char]): var char = x[0]
func firstL(x: openArray[int]): lent int = x[0]

func atString(s: string): var char = firstC(s)
func atL(a: array[1, int]): lent int = firstL(a)
func directL(a: array[1, int]): lent int = a[0]
func atLS(s: seq[int]): lent int = firstL(s)

var va = [0]
first(va) = 5
echo va[0]
var s = "ab"
atString(s) = 'x'
echo s

let a = [7]
echo atL(a)
echo directL(a)
echo atLS(@[11, 12])

# through a proc-typed value: the call through the pointer agrees
let pd: proc (x: openArray[int]): var int {.nimcall.} = first
pd(va) = 12
echo va[0]
