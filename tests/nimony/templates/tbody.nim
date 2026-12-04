
import std / syncio

type
  X = object
    s: seq[string]

func use(x: int) = discard

template copyInto(x: var X; body: untyped) =
  let oldLen = x.s.len
  body
  use oldLen

type SymId = distinct int

template `[]`*(syms: seq[string]; s: SymId): string = syms[s.int]

proc main =
  var x = X(s: @["abc", "def"])
  copyInto x:
    copyInto x:
      echo "yes ", x.s[SymId(1)]

main()

# nim-lang/nimony#2625: a bare `typedesc` template parameter used as a
# generic argument.
type Res[T] = object
  ok: bool

proc err[T](): Res[T] =
  Res[T](ok: false)

template guard(T: typedesc; x: int) =
  if x < 0:
    return err[T]()

proc check(x: int): Res[float] =
  guard(float, x)
  Res[float](ok: true)

proc checkPassive(x: int): Res[float] {.passive.} =
  guard(float, x)
  Res[float](ok: true)

echo check(3).ok, " ", check(-3).ok
echo checkPassive(3).ok, " ", checkPassive(-3).ok

# a type class as the parameter and return type of a template
template same(x: SomeInteger): SomeInteger = x
echo same(4)

# a template with a bare `typedesc` parameter as a top-level field and
# parameter type: both are checked before the routine bodies are
template Id(x: typedesc): untyped = x
type HasId = object
  s: Id(int)
func takeId(a: Id(int)): int = a + 1
echo takeId(HasId(s: 4).s)
