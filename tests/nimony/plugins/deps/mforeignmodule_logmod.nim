import std/syncio
type LogEffect* = object
proc logIt*(s: string) {.tags: [LogEffect].} =
  echo s
proc plainIt*(s: string) =
  echo s
