import std/syncio

type
  Shade* = enum
    light = "LIGHT", dark

proc showShade*(s: Shade) = echo $s

type
  Tint* = enum
    warm, cold

func `$`*(t: Tint): string = "custom-" & (if t == warm: "w" else: "c")
