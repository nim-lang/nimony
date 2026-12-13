# Polymorphic recursion must hit the instantiation depth limit, not diverge.
type Box[N: static[int]] = object
  value: int

proc toBox[N: static[int]](x: int): Box[N] =
  discard toBox[N+1](x)
  Box[N](value: x)

discard toBox[0](3)
