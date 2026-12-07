# A routine declared in a `for` body has its own loops inlined too (#3350).
import std/syncio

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
