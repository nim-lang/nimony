# nimony#3427: a generic sum type instantiated before its declaration in the
# same type section.
import std/syncio

type
  Holder = object
    m: Mask[int] = Only()
    s: Mask[string] = All()
  Mask[T] = object
    case
    of All:
      discard
    of Only:
      only: seq[T]

let h = Holder()
case h.m
of All(): echo "all"
of Only(x): echo "only ", x.len
case h.s
of All(): echo "all"
of Only(_): echo "only"
