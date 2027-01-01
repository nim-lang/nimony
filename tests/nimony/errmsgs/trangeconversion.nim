# A conversion to `uint8` wraps, so `uint8(-i)` lies in `0 .. 200` only if `-i` does. The
# end that is the type's own, here 0, must be asked of the operand as well: with
# `i == 10` the value is 246.
{.feature: "staticContracts".}

type
  FromLow = range[0'u8 .. 200'u8]
  ToHigh = range[5'u8 .. 255'u8]
  Neg = object
    first: range[-200 .. -199]
    last: range[9 .. 10]
  NegHigh = object
    first: range[-300 .. -299]
    last: range[-6 .. -5]
  Mul = object
    first: range[-1 .. 0]
    last: range[3 .. 4]
  MulHigh = object
    first: range[1 .. 2]
    last: range[99 .. 100]

func neg(i: int; b: Neg): FromLow =
  result = 0
  if i >= -1000 and i <= 1000 and b.first <= i and i <= b.last: result = uint8(-i)

func negHigh(i: int; b: NegHigh): ToHigh =
  result = 5
  if i >= -1000 and i <= 1000 and b.first <= i and i <= b.last: result = uint8(-i)

func mul(i: int; b: Mul): FromLow =
  result = 0
  if i >= -1000 and i <= 1000 and b.first <= i and i <= b.last: result = uint8(50 * i)

func mulHigh(i: int; b: MulHigh): ToHigh =
  result = 5
  if i >= -1000 and i <= 1000 and b.first <= i and i <= b.last: result = uint8(5 * i)
