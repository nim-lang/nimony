type Conn* = ref object
  n: int

func newConn*(): Conn = Conn(n: 7)
func value*(c: Conn): int = c.n
