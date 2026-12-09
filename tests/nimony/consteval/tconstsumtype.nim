import std/[opt, syncio]

# A value of a sum type declared in another module reaches the
# compile-time serializer.

type
  Settings = object
    port: Opt[int]
    name: string

const
  o = some(3)
  d = Settings(port: some(80), name: "x")

echo o.isSome, " ", o.get(0)
echo d.port.get(0), " ", d.name
