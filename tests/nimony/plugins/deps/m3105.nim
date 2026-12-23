type Foo* = object
  x*: int

func mk*(): seq[Foo] = @[Foo(x: 1)]
