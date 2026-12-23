iterator two*(): int =
  yield 1
  yield 2

func runA*(): int =
  result = 0
  for x in two():
    func inner(): int = 10
    result += inner()
