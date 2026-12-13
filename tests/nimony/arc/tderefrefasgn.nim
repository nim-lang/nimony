# issue #3478: `r[] = value` where `r` is a `ref` to an object with a destructor
import std/syncio

type
  Lamp = object
    name: string
    fuel: int
  Base = object of RootObj
    name: string
    fuel: int

proc main =
  var lamp: ref Lamp = (ref Lamp)(fuel: 1)
  lamp[] = Lamp(name: "a", fuel: 3)
  echo lamp.fuel, " ", lamp.name

  var other: ref Lamp = (ref Lamp)(name: "b", fuel: 4)
  lamp[] = other[] # copy through a deref
  echo lamp.fuel, " ", lamp.name, " ", other.name

  var local = Lamp(name: "c", fuel: 5)
  lamp[] = local # last read: move
  echo lamp.fuel, " ", lamp.name

  lamp[] = lamp[] # self assignment
  echo lamp.fuel, " ", lamp.name

  var b: ref Base = (ref Base)(fuel: 1)
  b[] = Base(name: "d", fuel: 6)
  echo b.fuel, " ", b.name

main()

var g: ref Lamp = (ref Lamp)(fuel: 1)
g[] = Lamp(name: "e", fuel: 7)
echo g.fuel, " ", g.name
