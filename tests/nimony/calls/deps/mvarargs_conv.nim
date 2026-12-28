type Node* = object
  s*: string
proc conv*(x: string): Node = Node(s: x)
proc conv*(x: int): Node = Node(s: "i" & $x)
