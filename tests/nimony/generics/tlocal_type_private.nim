import deps/mlocal_type_invoke

# `R`'s body may read `k`; `touchK`, written in another module, may not.
proc run[T](v: T) =
  type R = object
    k: int
    x: T
  touchK(R(k: 1, x: v))

run(1)
