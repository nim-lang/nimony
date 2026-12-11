import tcyclic_a {.cyclic.}

type B* = object

func fromB*(): int = 2

func useA*(a: A): int = fromA()
