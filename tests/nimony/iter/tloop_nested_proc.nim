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

# A routine declared in a `for` body has its own loops inlined too (#3350).
for i in 0..1:
  proc foo() =
    for j in 0..1:
      discard

for i in 0..1:
  proc show() {.closure.} =
    for j in 0..1:
      echo i, " ", j
  show()

for i in 0..1:
  func bar(): int =
    result = 0
    for j in 0..2:
      if j == 1: continue
      result += j
  echo bar()
