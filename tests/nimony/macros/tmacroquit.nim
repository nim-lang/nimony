# A macro call that ends the program without a result is an error at the call;
# it does not get the expansion of the call before it.
import std/[syncio, macros]

macro pick(x: untyped): untyped =
  if x.kind == nnkStrLit: quit 0
  result = x

echo pick(3)
echo pick("s")
