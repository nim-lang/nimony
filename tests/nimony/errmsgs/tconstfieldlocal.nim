# A `const` that reads a parameter is refused, also when a field has the
# parameter's name: the evaluation must not take the parameter for the field
# and then read the imported `width` (#1130 of nimony-bugs-llms).
import deps/mconstfieldlocal

type
  Box = object
    width: int
  Tag = object
    id: int

proc size(): int = sizeof(Box)
proc first(a, b: int): int = a
proc same(t: Tag): Tag = t

proc viaImport(width: int) =
  const r = first(width, size())
  discard r

proc viaConstructor(id: int) =
  const r = same(Tag(id: id))
  discard r

viaImport(5)
viaConstructor(5)
