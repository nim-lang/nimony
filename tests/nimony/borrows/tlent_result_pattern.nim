# A `lent` result borrows a value a pattern binds over a read-only parameter,
# like a plain field of it: it never writes through it (#3426).


import std/syncio

type
  Pred = object
    name: string
  Cond = object
    case
    of Atom:
      atom: Pred
    of AllOf:
      allOf: seq[Pred]

iterator atoms(c: Cond): lent Pred =
  case c
  of Atom(atom): yield atom
  of AllOf(list):
    for atom in list: yield atom

proc firstAtom(c: Cond): lent Pred =
  case c
  of Atom(atom): result = atom
  of AllOf(list): result = list[0]

proc main =
  let c = Cond.AllOf(allOf: @[Pred(name: "a"), Pred(name: "b")])
  for p in atoms(c): echo p.name
  echo firstAtom(Cond.Atom(atom: Pred(name: "c"))).name

main()
