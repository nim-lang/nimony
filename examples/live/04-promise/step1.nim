# An order that has begun is finished by the recipe it began with, also when that
# recipe is replaced while the order waits. No order gets half of each.
import std / [syncio, os, threadpool, ioring]

proc pause() {.passive.} =
  var res = 0
  let c = delay()
  discard submitTimeout(afterMs(60), c, addr res)
  suspend()

proc order() {.passive.} =
  var done = "old recipe: bake"
  pause()
  done.add ", cool"
  pause()
  done.add ", pack"
  echo done
  flushFile stdout

proc takeOrder() =
  submit delay(order())

proc main() =
  # New orders come from here. The next round of this loop calls the new version.
  initPool()
  while true:
    takeOrder()
    sleep 20

main()
