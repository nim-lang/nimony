proc xgen*[T](v: T): int =
  type B = object
    t: T
  var s: seq[B] = @[B(t: v), B(t: v)]
  result = s.len
