# A proc type with a `varargs[T]` parameter means the same inside a template,
# also one of another module.
import std/syncio
import deps/mvarargs_proctype

proc texts(xs: varargs[string, `$`]): int = xs.len
template local(f: proc (xs: varargs[int]): int {.nimcall.}): int = f(1, 2)
template converted(f: proc (xs: varargs[string, `$`]): int {.nimcall.}): int = f("a", "b")
template unused() =
  let g: proc (xs: varargs[int]): int {.nimcall.} = count
  echo g(1, 2)

echo local(count), " ", converted(texts)
echo viaLocal()
echo apply(count, echo "body")
