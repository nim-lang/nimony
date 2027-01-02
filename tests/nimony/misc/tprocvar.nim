import std / syncio

type
  Callback = proc (a, b: int)
  Reader = proc (xs: openArray[int]): int {.nimcall.}
  Counter = proc (xs: varargs[int]): int {.nimcall.}
  Node = object
    visit: proc (n: Node): int {.nimcall.}
    value: int

proc first(xs: openArray[int]): int = xs[0]

proc count(xs: varargs[int]): int = xs.len

proc valueOf(n: Node): int = n.value

proc theProc(a, b: int) =
  echo a, " ", b

proc main =
  var c: Callback = theProc
  c(1, 3)
  let read: Reader = first
  echo read([42])
  let counter: Counter = count
  echo counter(1, 2)
  let node = Node(visit: valueOf, value: 5)
  echo node.visit(node)

main()
