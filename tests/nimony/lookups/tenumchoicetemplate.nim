# A template's ambiguous enum field is resolved by the expected type at the
# expansion, as the bare name would be (llms#436).
import std/syncio
type A = enum red, green
type B = enum blue, red
template t(): untyped = red
let x: B = t()
echo ord(x)
