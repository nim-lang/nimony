# `cstring` slots of constant data: each one holds the address of its literal.
import std/syncio

type
  Person = object
    id: int32
    name: cstring
    tail: uint8
  Label = distinct cstring
  Variant = object
    case k: bool
    of true: s: cstring
    else: n: int

const
  Names: array[2, cstring] = ["one", "two"]
  Persons: array[2, Person] = [Person(id: 1, name: "ab", tail: 7),
                               Person(id: 2, name: "", tail: 9)]
  Pair: (int, cstring) = (4, cstring"pair")
  Nested: array[2, array[2, cstring]] = [[cstring"a", cstring"b"], [cstring"c", cstring"d"]]
  Labels: array[1, Label] = [Label(cstring"label")]
  Variants: array[2, Variant] = [Variant(k: true, s: "vv"), Variant(k: false, n: 5)]
  Maybe: array[2, nil cstring] = [cstring"set", nil]

# a global's initial value is static data too, but it can be written to
var g = Names
let l = Names
echo $g[1], " ", $l[0]
g[1] = "three"
echo $g[1], " ", $Names[1]

proc main =
  for n in Names:
    echo $n
  var i = 1
  echo Names[i][2], " ", $Names[0]
  for i in 0..1:
    echo Persons[i].id, " [", $Persons[i].name, "] ", Persons[i].tail
    echo $Nested[i][1]
  echo Pair[0], " ", $Pair[1]
  echo $cstring(Labels[0])
  echo $Variants[0].s, " ", Variants[1].n
  echo Maybe[0] == nil, " ", Maybe[1] == nil
main()
