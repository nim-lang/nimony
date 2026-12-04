# A local enum's `$` in a generic proc instantiated several times: each
# instance gets exactly one `$` of its own, reached directly, via `echo`, from
# nested procs and at compile time; a user-defined `$` still wins.
import std/syncio

type G = enum ga, gb

proc main[T]() =
  type E = enum ea, eb
  type H = enum ha = 1, hb = 5
  proc show(e: E) = echo e
  proc str(e: E): string = $e
  show eb
  echo str(ea)
  let s = $eb
  echo s
  const t = $hb
  let u = static($ea)
  var a: array[len($eb), int]
  const g = $gb
  when $eb == "eb":
    echo t, " ", u, " ", a.len, " ", g
  type K = enum ka, kb, kc
  const computed = $succ(ka) & " " & $K(2) & " " & $low(K) & $pred(kc) & " " & $H(5)
  echo computed

proc strValued[T]() =
  type S = enum sa = (0, "A!"), sb = "B?"
  proc f(): S = sb
  const x = $f()
  echo x, " ", sa
  proc deeper() =
    type D = enum da, db
    echo db
  deeper()

proc userDollar[T]() =
  type U = enum ua, ub
  proc `$`(u: U): string = "user"
  echo $ub

template tm() =
  type F = enum fa, fb
  proc showF(f: F) = echo f
  showF fb

proc viaTemplate[T]() =
  tm()

main[int]()
main[float]()
main[string]()
viaTemplate[int]()
viaTemplate[float]()
strValued[int]()
strValued[float]()
userDollar[int]()
userDollar[float]()
