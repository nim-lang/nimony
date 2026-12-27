# A generic exception type is the same type in the module that raises it.
import std/syncio
import deps/[mgenericexc, mgenericraise]

for k in 1..2:
  try: fail(k)
  except E1[int] as e: echo "E1 ", e.v, " ", e of E2[int]

proc pass(k: int) {.raises: E1[int].} =
  try: fail(k)
  except E2[int] as e: echo "E2 ", e.v

try:
  pass 1
  pass 2
except E1[int] as e:
  echo "outer ", e.v
