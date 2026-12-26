# A declaration keeps what is known about its value, like an assignment does.
{.feature: "staticContracts".}
import std/syncio

type
  Node = ref object
    v: int

proc need(n: Node) = echo n.v

proc fromParam(y: Node) =
  let x: nil Node = y
  need x
  var z: nil Node = y
  need z
  z = nil
  z = y
  need z

proc fresh() {.raises.} =
  let x: nil Node = Node(v: 2) # a failed allocation raises here
  need x

proc pointer(p: ptr int) =
  let q: nil ptr int = p
  echo q[]

proc inLoop(y: Node) =
  for i in 0 ..< 2:
    var x: nil Node = y
    need x
    x = nil

fromParam Node(v: 1)
try:
  fresh()
except:
  discard
var n = 3
pointer addr n
inLoop Node(v: 4)
