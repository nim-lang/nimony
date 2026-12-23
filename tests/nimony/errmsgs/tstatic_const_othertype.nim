# A `const` of another object type does not satisfy a `static` object
# parameter, even when the field layout is identical (#3585).
type
  Mask = object
    bits: uint64

  Other = object
    bits: uint64

  Box[M: static Mask] = object

const mask = Mask(bits: 1'u64)
const otherMask = Other(bits: 1'u64)

var ok {.used.}: Box[mask]
var a {.used.}: Box[otherMask]
