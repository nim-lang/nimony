# `std/typetraits` is implemented entirely by a template plugin — no compiler
# magic. The plugin asks for what it needs: a nominal type arrives as an opaque
# symbol, the plugin answers `needTypes(sym)`, and the compiler re-runs it with
# that declaration attached. That is the `getImpl` a plugin otherwise lacks.

import std / [assertions, syncio, typetraits]

type
  MyInt = distinct int
  MyOtherInt = distinct MyInt
  MyFloat = distinct float
  Foo[T] = object
    x: T
  StaticFoo[N: static[int], T] = object
    data: array[N, T]

block distinctBaseRecursive:
  var a: distinctBase(MyOtherInt)
  a = 12
  echo a

block distinctBaseShallowOnly:
  var b: distinctBaseShallow(MyOtherInt)
  b = MyInt(7)
  echo int(b)

block distinctBaseOnNonDistinct:
  # a non-distinct type must pass through unchanged
  var c: distinctBase(int)
  c = 5
  echo c

block genericHeadReinstantiated:
  type FooFloat = genericHead(Foo[int])[float]
  var a = default(FooFloat)
  a.x = 2.5
  echo a.x

block genericHeadAsTypeDecl:
  type Bar = genericHead(Foo[string])[int]
  var b = default(Bar)
  b.x = 7
  echo b.x

block genericHeadCrossModule:
  # `seq` is declared in another module: the type closure has to follow the
  # symbol across the module boundary
  var s: genericHead(seq[string])[int] = @[]
  s.add 5
  echo s[0]

block stripGenericParamsPassesNonGenericsThrough:
  var c: stripGenericParams(int)
  c = 3
  echo c

block deferredInsideGeneric:
  # `distinctBase(T)` cannot be answered while `T` is a type variable — the
  # compiler answers the plugin's request for `T` with a `(typevar …)`
  # declaration, so the plugin returns `deferExpansion()`. The call survives generic-body sem as
  # `(at distinctBase T)` and is asked again once each instantiation has
  # substituted — here once as `MyInt`, once as `MyFloat`, once as `int`.
  proc unwrap[T](x: T): distinctBase(T) =
    result = distinctBase(T)(x)

  echo unwrap(MyInt(12))
  echo unwrap(MyFloat(2.5))
  echo unwrap(7)

block nameBuiltinAndCompositeTypes:
  echo $int
  echo $int32
  echo $bool
  echo $float
  echo $float32
  echo $array[3, int64]
  echo $seq[float64]
  echo $Foo[int]
  echo $StaticFoo[3, float32]
  echo $Foo[seq[Foo[string]]]
  echo $Foo[Foo[Foo[MyInt]]]

block nameTypeParameters:
  proc echoNAndT[N: static[int]; T](x: StaticFoo[N, T]) =
    echo $N
    echo $T
  echoNAndT(default(StaticFoo[3, float32]))

block nameRefObjectValues:
  # `type T = ref object` is `ref T.Obj` once sem splits the object off; a
  # value of type `T` still renders as `T`. A `ref` to a named object keeps
  # its prefix.
  type
    Node = ref object
    PNode = ptr object
      x: int
    GenRef[T] = ref object
      x: T
    O = object
    R = ref O
  let n = Node()
  let p = cast[PNode](nil)
  let g = GenRef[int]()
  let r = R()
  echo $typeof(n)
  echo $typeof(p)
  echo $typeof(g)
  echo $typeof(@[n])
  echo $Node
  echo $typeof(r)

block supportsCopyMemTuples:
  # A tuple is plain data when its fields are; so is an object holding one.
  type
    Pair = tuple[a: int, b: int]
    Unnamed = (int, char)
    Holder = object
      pair: tuple[a: int, b: float]
    Owning = tuple[a: int, s: string]
  echo supportsCopyMem(Pair)
  echo supportsCopyMem(Unnamed)
  echo supportsCopyMem(Holder)
  echo supportsCopyMem(Owning)

type
  NamedAlias = tuple[name: string, age: int]
  GenTuple[T] = tuple[value: T]
  GenPair[T] = (T, T)
  Fields = object
    a: int

func describe[T](x: T): string =
  when isNamedTuple(T): "named" else: "not named"

block namedTuples:
  echo isNamedTuple(tuple[a: int])
  echo isNamedTuple(NamedAlias)
  echo isNamedTuple(GenTuple[Foo[int]])
  echo isNamedTuple((string, int))
  echo isNamedTuple(GenPair[int])
  echo isNamedTuple(tuple[])
  echo isNamedTuple(Fields)
  echo isNamedTuple(int)
  echo describe((a: 1, b: "x"))
  echo describe((1, "x"))
  echo describe(Fields(a: 1))
