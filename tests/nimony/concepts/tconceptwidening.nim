## Concept requirements are checked the way a call is resolved (issue #2275):
## an argument may widen to meet a requirement, and a `template` may stand in
## for a `func` requirement (`$` for `string` is one).

import std/[assertions, syncio]

func widen(x: int64): string = $x

type
  Widenable = concept
    func widen(x: Self): string
  Foo = concept of Stringable

func foo[T: Foo](x: T): string = $x
func bar[T: Stringable](x: T): string = $x
func wide[T: Widenable](x: T): string = widen(x)

assert wide(42'i8) == "42"

echo foo(42'i64)
echo foo(42'i8)
echo bar(42'i8)
echo foo(42'u8)
echo foo("abc")
echo foo(true)
