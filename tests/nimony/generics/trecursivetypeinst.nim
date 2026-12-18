type Foo[N: static[int]] = object
  next: ref Foo[N+1]
var x: Foo[0]
