type
  E1*[T] = ref object of RootObj
    v*: T
  E2*[T] = ref object of E1[T]
