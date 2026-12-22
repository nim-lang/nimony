# A constructor of a zero-sized type in value position: an empty object, also
# through a generic, and `array[0, T]`. The wasm leg refused all three with
# "constructor of unknown size" (#3429).
import std/syncio

type
  Unit = object
  Outcome = object
    case
    of Done:
      val: Unit
    of Failed:
      msg: string
  Either[T] = object
    case
    of Ok:
      item: T
    of Err:
      reason: string

proc done(v: sink Unit): Outcome =
  result = Outcome.Done(val: v)

proc ok[T](v: sink T): Either[T] =
  result = Either[T].Ok(item: v)

proc count(a: sink array[0, int]): int = a.len

case done(Unit())
of Done(_): echo "done"
of Failed(m): echo m

case ok(Unit())
of Ok(_): echo "ok"
of Err(m): echo m

echo count([])
