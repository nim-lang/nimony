# An exit handler may call `addExitProc`; the handler it adds is dropped.
# A handler's `setProgramResult` does not change the exit status (llms#559).
import std/[exitprocs, syncio]

proc inner() =
  echo "inner"

proc outer() =
  echo "outer"
  addExitProc(inner)

proc first() =
  echo "first"
  setProgramResult(6)

addExitProc(first)
addExitProc(outer)
echo "main"
