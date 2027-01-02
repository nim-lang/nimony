import std/[syncio, options]
template Partial[T](t: typedesc[T]): typedesc {.plugin: "deps/mpartial".}
type Choice = object
  case kind: bool
  of true: text: string
  of false: number: int
var p: Partial(Choice)
