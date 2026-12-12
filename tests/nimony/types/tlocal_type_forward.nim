# A type in a local type section can name a type declared later in it.
import std/syncio

proc main() =
  type
    A = object
      b: B
      e: E
      s: S
      d: D
    S = seq[B]
    D = distinct int
    E = enum
      ea, eb
    B = object
      a: int
    R = ref object
      q: Q
    Q = object
      v: int
    P = ptr object
      q: Q
    C = object of Base
      z: int
    Base = object of RootObj
      y: int
    Alias = Target
    Target = int
  let x = A(b: B(a: 1), e: eb, s: @[B(a: 2)], d: D(3))
  echo x.b.a, " ", $x.e, " ", x.s[0].a, " ", int(x.d)
  echo R(q: Q(v: 4)).q.v
  var q = Q(v: 5)
  let p = cast[P](addr q)
  echo p.q.v
  let c = C(y: 6, z: 7)
  echo c.y, " ", c.z
  let al: Alias = 8
  echo al
  block:
    type
      X = object
        y: Y
      Y = object
        k: int
    echo X(y: Y(k: 9)).y.k

main()

block:
  type
    TX = object
      ty: TY
    TY = object
      k: int
  echo TX(ty: TY(k: 10)).ty.k

# a section that ends a routine or template body is still a statement
proc tail() =
  echo 11
  type
    TA = object
      b: TB
    TB = object
      a: int

template endsWithSection() =
  type
    EA {.inject.} = object
      a: int
    EB {.inject.} = object
      a: EA

tail()
endsWithSection()
echo EB(a: EA(a: 12)).a.a

# the same in a generic proc: at its definition, and in each instance
proc genericForward[T](v: T) =
  type
    GA = object
      b: GB
    GB = object
      a: int
  echo GA(b: GB(a: 13)).b.a

proc genericSelfRef[T](v: T) =
  type N = ref object
    next: N
    x: int
  echo N(next: N(x: 14), x: 0).next.x

genericForward(1)
genericForward("s")
genericSelfRef(1)
genericSelfRef("s")
