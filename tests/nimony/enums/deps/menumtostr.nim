import std/syncio

type
  Shade* = enum
    light = "LIGHT", dark

proc showShade*(s: Shade) = echo $s
