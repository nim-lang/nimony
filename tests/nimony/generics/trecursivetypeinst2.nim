type Foo[T] = object
  next: ref Foo[seq[T]]
var x: Foo[int]
