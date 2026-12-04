# Each copy of a loop body declares its own instance of a nested routine; the
# copies of different routines must not share a name (#2645).
import std/syncio

func first(): int =
  result = 0
  for i in 0..<2:
    func v(): int = 42
    result += v()

func second(): int =
  result = 0
  for i in 0..<2:
    func v(): int = 21
    result += v()

echo first(), " ", second()
