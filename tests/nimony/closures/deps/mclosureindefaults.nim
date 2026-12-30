type
  Handler* = proc (n: int): int {.closure.}
  Numbers* = iterator (): int {.closure.}
  Holder* = object
    h*: Handler
  Base* = object of RootObj
    inherited*: Handler
  Everything* = object of Base
    numbers*: Numbers
    pair*: tuple[h: Handler, arg: int]
    handlers*: array[2, Handler]
    nested*: Holder
  WithDefault* = object
    arg*: int
    h*: Handler = twice
  WithNil* = object
    arg*: int
    h*: nil Handler = nil

proc twice*(n: int): int {.closure.} = n * 2

proc adder*(k: int): Handler =
  result = proc (n: int): int {.closure.} = n + k

proc numbersFrom(k: int): Numbers =
  result = iterator (): int {.closure.} =
    yield k
    yield k + 1

proc everything*(k: int): Everything =
  Everything(inherited: adder(k), numbers: numbersFrom(k), pair: (adder(k + 1), k),
             handlers: [adder(k + 2), adder(k + 3)], nested: Holder(h: adder(k + 4)))

proc withDefault*(k: int): WithDefault = WithDefault(arg: k)

proc withNil*(k: int): WithNil = WithNil(arg: k, h: adder(k))
