# Two versions side by side, both alive and both open to changes. Give the new one a
# name of its own and leave the old one in the source: each goes its own way, in the
# middle of its loop. Under the same name the old loop would become the new one.
import std / [syncio, os, rawthreads, atomics]

var alto, bass = 0
var singers = 0
var threads {.noinit.}: array[3, RawThread]

proc singAlto(p: pointer) {.nimcall.} =
  while atomicLoad(bass) < 3:   # then the bass can do without it
    atomicStore(alto, 2)
    sleep 1
  atomicStore(alto, 0)

proc singBass(p: pointer) {.nimcall.} =
  while true:
    atomicStore(bass, 3)
    sleep 1

proc join(voice: int; sing: proc (p: pointer) {.nimcall.}) =
  {.cast(assumeSync).}:     # only the first thread uses these globals
    if singers < voice:
      singers = voice
      try: create threads[voice], sing, nil
      except: quit "no singer"

proc main() =
  while true:
    join 1, singAlto
    join 2, singBass
    echo "alto sings verse ", atomicLoad(alto), ", bass verse ", atomicLoad(bass)
    flushFile stdout
    sleep 30

main()
