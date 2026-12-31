# An iterator of another module used as a value.
import std/syncio
import deps/miter_value
let v = chars2
for x in v("ab"): echo x
