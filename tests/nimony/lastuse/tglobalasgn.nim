## `g = f()` where `f` reads the global `g`: the old value must outlive the call
## although the right-hand side does not mention `g`.

import std / [syncio, locks]

type
  Obj = object
    name: string

var
  s = "a string that lives on the heap " & $1
  o = Obj(name: "an object field on the heap " & $1)
  lock: Lock
  t {.threadvar.}: string

proc longer(): string {.noinline.} =
  {.cast(assumeSync).}:
    result = s & "!"

proc longerLocked(): string {.noinline.} =
  acquire lock
  {.cast(assumeSync).}:
    result = s & "?"
  release lock

proc longerField(): string {.noinline.} =
  {.cast(assumeSync).}:
    result = o.name & "!"

proc longerObj(): Obj {.noinline.} =
  {.cast(assumeSync).}:
    result = Obj(name: o.name & "?")

proc longerThreadvar(): string {.noinline.} = t & "!"

func id(x: string): string {.noinline.} = x & "."

proc insideProc() =
  t = longerThreadvar()

initLock lock

s = longer()
echo s
s = longerLocked()
echo s
s = id(longer()) # the reading call is nested in a `func` call
echo s

o.name = longerField()
echo o.name
o = longerObj()
echo o.name
o = Obj(name: longerField()) # nested in a constructor
echo o.name

t = "a threadvar that lives on the heap " & $1
t = longerThreadvar()
echo t
insideProc()
echo t

let viaPointer = longerThreadvar
t = viaPointer()
echo t

deinitLock lock
