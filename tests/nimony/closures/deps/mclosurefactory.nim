type
  Handler* = proc (n: int): int {.closure.}
  Numbers* = iterator (): int {.closure.}
  Maker* = proc (k: int): Handler {.closure.}

proc adder*(k: int): Handler =
  result = proc (n: int): int {.closure.} = n + k

proc numbersFrom*(k: int): Numbers =
  result = iterator (): int {.closure.} =
    yield k
    yield k + 1

proc maker*(j: int): Maker =
  result = proc (k: int): Handler {.closure.} = adder(j + k)

proc checkedAdder*(k: int): Handler {.raises.} =
  if k < 0: raise ValueError
  result = adder(k)

proc adderAndArg*(k: int): tuple[h: Handler, arg: int] = (adder(k), k)

proc adders*(k: int): array[2, Handler] = [adder(k), adder(k + 1)]

proc callWithOne*(h: Handler): int {.passive.} =
  result = h(1) + 1
