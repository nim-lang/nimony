# A converter to `R = ref O` attaches to `O` but does not produce an `O`.
type
  O = object
    v: int
  R = ref O

converter toR(x: int): R = R(v: x)

proc f(o: O) = discard
f(3)
