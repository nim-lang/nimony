# A converter for another parameter leaves a `varargs` slot alone.
import std/syncio
template afterView(r: openArray[int]; xs: varargs[untyped]) =
  for x in unpack(): echo x
  echo r.len
afterView([5], "p", "q")
type Text = object
  len: int
converter toText(x: string): Text = Text(len: x.len)
template typedAfter(r: Text; xs: varargs[typed]) =
  for x in unpack(): echo x
  echo "text ", r.len
typedAfter("abc", 'p', 2)
template beforeView(xs: varargs[untyped]; r: openArray[int]) =
  for x in unpack(): echo x
  echo r.len
beforeView("p", "q", [5])
beforeView("p", "q", r = [5, 6])
