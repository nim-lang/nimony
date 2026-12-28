import std/syncio, mvarargs_conv
type Base* = ref object of RootObj
proc show*(xs: varargs[Node, mvarargs_conv.conv]) = echo xs.len, " ", xs[0].s
proc showAfter*[T](a: T; xs: varargs[Node, mvarargs_conv.conv]) = echo xs.len, " ", xs[0].s
method show*(b: Base; xs: varargs[Node, mvarargs_conv.conv]) {.base.} = echo "Base ", xs[0].s
let callback*: proc (xs: varargs[Node, mvarargs_conv.conv]) {.nimcall.} = show
