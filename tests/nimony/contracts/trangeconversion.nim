# A conversion is looked through when what it converts is shown to fit its type:
# then it keeps the value. Where it does not fit, see
# `tests/nimony/errmsgs/trangeconversion.nim`.
{.feature: "staticContracts".}

type
  FromLow = range[0'u8 .. 200'u8]
  ToHigh = range[5'u8 .. 255'u8]
  Neg = object
    first: range[-200 .. -199]
    last: range[-1 .. 0]
  NegHigh = object
    first: range[-255 .. -254]
    last: range[-6 .. -5]
  Mul = object
    first: range[0 .. 1]
    last: range[3 .. 4]
  MulHigh = object
    first: range[1 .. 2]
    last: range[50 .. 51]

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
