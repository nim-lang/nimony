# an array index is ordinal: a key of another type is refused at the key
import std/syncio
let a = ["s": 1, "t": 2]
let b = [1.5: 'x']
echo a.len, b.len
proc p(x: var int) =
  let c = [x: 1] # an ordinal behind `var`: refused for not being a constant
