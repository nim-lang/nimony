# A template parameter after a `varargs` slot gets the argument after the
# slot (llms#824).
import std/syncio

template untypedTail(xs: varargs[untyped]; last: int) =
  for x in unpack():
    echo "untyped ", x
  echo "last ", last

template typedTail(xs: varargs[typed]; last: int) =
  for x in unpack():
    echo "typed ", x
  echo "last ", last

template intTail(xs: varargs[int]; last: float) =
  for x in unpack():
    echo "int ", x
  echo "last ", last

# An empty `varargs` slot next to a defaulted parameter (llms#827).
template defaultAfter(xs: varargs[int]; last = 5) =
  echo "last ", last

template defaultBefore(first = 6; xs: varargs[int]) =
  echo "first ", first

untypedTail(1, 2, 3)
untypedTail(1, 2, last = 3)
typedTail("a", 'b', 4)
intTail(1, 2, 3.5)
intTail(last = 0.5)
defaultAfter()
defaultBefore()

# A `varargs[untyped]` parameter as a tuple element of a checked template (llms#400).
template pairWith(xs: varargs[untyped]): untyped = (xs, 1)
echo pairWith(5)[0]

# ... as a set and an array element (llms#904).
template setWith(xs: varargs[untyped]): untyped = {xs, 'c'}
echo 'a' in setWith('a')
template arrayWith(xs: varargs[untyped]): untyped = [xs, 1]
echo arrayWith(5)[0]
