# A divisor that is zero at compile time is a compile-time error, signed or
# not, like a literal index outside its array.
const Z = 0
let q = 1 div Z
let r = 7'u8 mod 0'u8
