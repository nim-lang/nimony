# A routine-level const that a nested routine reads moves out with the routine
# when lambdalifting lifts it (#2641).
import std/syncio

func first(values: openArray[int]): int = values[0]

func test(): int =
  const table = [42]
  const k = 3
  func run(): int = first(table) + k
  run() + first(table)

func deep(): int =
  const t = [1, 2]
  func mid(): int =
    func inner(): int = first(t) + t[1]
    inner()
  mid()

func withCapture(x: int): int =
  const t = [10]
  func c(): int {.closure.} = first(t) + x
  c()

func sameName(): int =
  const table = [7]
  func run(): int = first(table)
  run()

block:
  const bt = [5]
  func r(): int = first(bt)
  echo r()

echo test(), " ", deep(), " ", withCapture(1), " ", sameName()
