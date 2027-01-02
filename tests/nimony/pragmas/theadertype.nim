# A module that uses an imported type only in a proc signature or a local
# still has to include the type's header (lengc used to include it only when
# the type was reached through an object field).
import std/syncio
import deps/mheadertype

func roundTrip(x: int): int =
  let p: Port = toPort(x)
  result = portVal(p)

echo roundTrip(8080)

# In a `push header` section only the imported types come from the header: the
# others, an enum and an object, are declared.
{.push header: "<stdlib.h>".}
type
  DivT {.importc: "div_t".} = object
    quot, rem: int32
  Kind = enum
    kindA, kindB
  Node = ref object
    d: DivT
    kind: Kind
{.pop.}

let node = Node(d: DivT(quot: 1, rem: 3), kind: kindB)
echo node.d.rem, " ", node.kind
