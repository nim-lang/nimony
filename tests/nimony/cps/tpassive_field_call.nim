import std / syncio

# A `.passive` proc value called straight off an object's field. The field's
# type is read from the object's type declaration, which is already in its
# wrapper form by the time a call further down the module is lowered.

type
  Note = proc (x: int) {.passive.}
  Calc = proc (x: int): int {.passive.}
  Name = proc (x: int): string {.passive.}
  Entry = object
    note: Note
    calc: Calc
    name: Name
    inl: proc (x: int) {.passive.}

proc note(x: int) {.passive.} = echo "note ", x
proc calc(x: int): int {.passive.} = result = x * 2
proc name(x: int): string {.passive.} = result = "n" & $x
proc offElement(es: seq[Entry]; i: int) {.passive.} =
  es[i].note(1)
  es[i].inl(2)
  echo "calc ", es[i].calc(3)
  let n = es[i].name(4)
  echo "name ", n

proc offParam(e: Entry) {.passive.} =
  e.note(5)
  var c = 0
  c = e.calc(6)
  echo "calc ", c
  echo "name ", e.name(7)

proc main() =
  var es: seq[Entry] = @[]
  es.add Entry(note: note, calc: calc, name: name, inl: note)
  offElement(es, 0)
  offParam(es[0])

main()
