converter toInt(x: char): int = ord(x)
converter toIntG[T: enum](x: T): int = ord(x)
converter toTup(x: int): (int, int) = (x, x)
converter toFoo(x: int): Foo = discard
type E = enum a, b
discard toInt('a')
discard toIntG(b)
discard toTup(1)
discard toFoo(1)
