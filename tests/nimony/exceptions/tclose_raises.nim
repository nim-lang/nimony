# A `finally` that raises: the loop gets the error when the iterator runs to its
# end. When the iterator is closed there is no one to take it, as in any
# destructor, and it is dropped, for `.closure` and `.passive` iterators alike.
import std/syncio

proc shut(what: string; bad: bool) {.raises.} =
  echo "  shut ", what
  if bad: raise IOError

iterator c(bad: bool): int {.closure, raises, sideEffect.} =
  defer: shut("c", bad)
  yield 1
  yield 2

iterator p(bad: bool): int {.passive, raises, sideEffect.} =
  defer: shut("p", bad)
  yield 1
  yield 2

iterator files(): int {.closure, sideEffect.} =
  for f in 0 ..< 3:
    try:
      defer: shut("file", f < 2)
      yield f
    except: echo "  bad file ", f

proc run(bad: bool) =
  try:
    for x in c(bad): echo x
  except: echo "caught c"
  try:
    for x in p(bad): echo x
  except: echo "caught p"
  try:
    for x in c(bad):
      echo x
      break
    for x in p(bad):
      echo x
      break
    echo "left"
  except: echo "caught on the way out"

run(false)
run(true)
for x in files(): echo x
for x in files():
  echo x
  break
echo "end"
