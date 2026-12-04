
import std/[syncio]

func createCounter(): (proc(): int {.closure.}) =
  var count = 0
  result = func(): int {.closure.} =
    inc count
    return count

let counter = createCounter()
echo counter() # 1
echo counter() # 2
echo counter() # 3

func createNilClosure(): (nil proc(): int {.closure.}) =
  var count {.used.} = 0
  result = nil

let _ = createNilClosure()
