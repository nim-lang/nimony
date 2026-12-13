# A ref that `std/marshal` loads as a back-reference is owned once per
# reference to it, no more: the shared node must be freed.
import std/[marshal, syncio]

{.feature: "lenientnils".}

type Node = ref object
  v: int

proc main() {.raises.} =
  let shared = Node(v: 7)
  let loaded = ($$(@[shared, shared])).to[:seq[Node]]
  echo loaded[0] == loaded[1], " ", loaded[1].v

try: main()
except: echo "main raised"
