import std/syncio
import deps/mforwardconverter

type Feet = object
  v: int

converter toFeet(x: int): Feet

proc showFeet(f: Feet) = echo f.v
proc main = showFeet(3)

converter toFeet(x: int): Feet = Feet(v: x * 3)

proc show(m: Meters) = echo m.v
show(4)
main()
