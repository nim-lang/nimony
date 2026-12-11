import std/syncio

{.plugin: "deps/moduletype_info.nim".}

type
  Box[T] = object
    val: T

var s: seq[int32] = @[]
var b: Box[float32] = Box[float32](val: 1.0'f32)
echo s.len, " ", b.val