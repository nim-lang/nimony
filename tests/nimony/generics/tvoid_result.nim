# A routine without a result matches `proc (): T` with `T = void`, written out
# or inferred (llms#1166).
import std/syncio

proc run[T](f: proc (): T {.nimcall.}): string =
  when T is void: result = "void"
  else: result = "value"

proc many[T](fs: seq[proc (): T {.nimcall.}]): string = run[T](fs[0])

proc hi() = discard
proc answer(): int = 42

let stored: seq[proc () {.nimcall.}] = @[hi]
echo run[void](hi), " ", run[void](proc () = discard), " ", many[void](stored)
echo run(hi), " ", run(proc (): void = discard), " ", many(stored)
echo run[int](answer), " ", run(answer)
