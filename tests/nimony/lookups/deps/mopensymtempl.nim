## Declares an open-symbol template plus `combine` overloads of its own, so the
## symbol choice baked at the declaration site is non-empty but incomplete.

func combine*(x, y: int): string = "int"
func combine*(x, y: bool): string = "bool"

template combined*(x, y: untyped): untyped = combine(x, y)
