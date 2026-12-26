import std/[syncio, options]
template Partial[T](t: typedesc[T]): typedesc {.plugin: "deps/mpartial".}
var p: Partial(int)
