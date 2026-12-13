# A concept may inherit from one declared later in the type section (nim-lang/nimony#2355).
import std/syncio

type
  SomeConcept* = concept
    func some(x: Self): Self

  UsesLater* = concept of LaterConcept
    func uses(x: Self): Self

  LaterConcept* = concept of SomeConcept
    func later(x: Self): Self

  # a generic chain declared child first
  Child[T] = concept of Parent[T]
    func child(x: Self; y: T): T
  Parent[T] = concept of Root
    func parent(x: Self): T
  Root = concept
    func root(x: Self): int

func some(x: int): int = x + 1
func later(x: int): int = x * 2
func uses(x: int): int = x - 3

func root(x: int): int = x
func parent(x: int): int = x + 1
func child(x: int; y: int): int = x + y

proc p[T: UsesLater](x: T): T = uses(later(some(x)))
proc q[S: Child[int]](x: S): int = child(x, parent(x)) + root(x)

echo p(3)
echo q(3)
