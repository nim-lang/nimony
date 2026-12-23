## A type must not satisfy a concept through a *generic* candidate whose own
## constraint it does not meet.
##
## `Renderable` requires `func renderIt(x: Self): string`. The only
## `renderIt` is `func renderIt*[T: enum](x: T): string`, and `char` is not
## an enum. Concept checking resolves the requirement like a call, so the
## candidate's `T: enum` is enforced and `char` is rejected at the call site,
## with the same diagnostic a type without any candidate gets.
##
## The two blocks below are the control (a type with no candidate at all) and
## the mechanism reduced to a single user-defined candidate. Both must report
## the same shape of error in the same place.
##
## Found while porting `std/packedsets`: `PackedSet[char]` used to type-check
## and then fail to instantiate its `$`. (`$` for `char` now lives in
## `system/dollars`, so `char` itself is `Stringable`; the remaining check is
## the generic candidate's constraint.)

type
  Unstringable = distinct int
    ## No `$` candidate in scope at all.

  Renderable = concept
    func renderIt(x: Self): string

func renderIt[T: enum](x: T): string = "<enum>"
  ## The *only* `renderIt`, and `char` does not satisfy its `T: enum`.

proc render[T: Stringable](x: T): string = $x

proc show[T: Renderable](x: T): string = renderIt(x)

block: # control: rejected at the call site, as it should be
  discard render(Unstringable(3))

block: # mechanism: the candidate's own `T: enum` constraint is not enforced
       # while checking `Renderable`, only once `show` is instantiated
  discard show('c')
