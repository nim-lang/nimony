# planetis-m/nimony-bugs-llms#474: a generic parameter has no default value
proc g[T = int](x: T) = discard
type O[T = int] = object
  x: T
proc s[N: static int = 3]() = discard
