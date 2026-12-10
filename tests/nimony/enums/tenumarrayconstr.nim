import std/syncio
type
  E1 = enum
    value1,
    value2
  E2 = enum
    value1,
    value2 = 4
  E3 = enum
    value1 = 4,
    value2

const
  Lookuptable = [
    E1.value1: "1",
    # no need to qualify value2, known to be E1.value2
    value2: "2"
  ]

echo Lookuptable[E1.value1]
echo Lookuptable[E1.value2]

var
  Lookuptable2 = [
    E1.value1: "1",
    value2: "2"
  ]
echo Lookuptable2[E1.value1]
echo Lookuptable2[E1.value2]

var
  Lookuptable3 = [
    E3.value1: "1",
    value2: "2"
  ]
echo Lookuptable3[E3.value1]
echo Lookuptable3[E3.value2]

# a key that is a `block` expression gives the start index like a literal one
const FromBlock = [(block: 1): "a", 2: "b"]
echo FromBlock[1], FromBlock[2]

template keyed(k: untyped): untyped = [k: "c", k+1: "d"]
echo keyed(0)[1]
# a conversion to a range type is a constant key
type R = range[2..5]
const RConst = R(3)
let byRange = [R(2): "e", R(3): "f"]
echo RConst, byRange[R(2)], byRange[R(3)]
# a generic definition's key may name a generic parameter: each instance folds it
proc keyedN[N: static int](): string =
  let a = ["e", N: "f"]
  result = a[N] & $low(a)
echo keyedN[1]()
# a `block` key yielding a field of a module enum and of a local enum
type Abc = enum ea, eb, ec
func localEnumKey(): string =
  type L = enum la, lb, lc
  let b = [(block: lb): "c", lc: "d"]
  result = b[lc]
echo [(block: ea): "x", eb: "y"][eb], localEnumKey()
# keys of an enum or char range type index by the range's base type
type AbcR = range[eb..ec]
type CharR = range['a'..'c']
let byEnumRange = [AbcR(eb): "g", AbcR(ec): "h"]
let byCharRange = [CharR('a'): 1, CharR('b'): 2]
echo byEnumRange[AbcR(ec)], byCharRange[CharR('b')]
