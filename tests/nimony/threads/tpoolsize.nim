## Test: left to itself the pool leaves one CPU free.

import std / [threadpool, cpuinfo, syncio]

proc main =
  initPool()
  echo "one CPU spare: ", workerCount == max(1, countProcessors() - 1)
  shutdownPool()

main()
