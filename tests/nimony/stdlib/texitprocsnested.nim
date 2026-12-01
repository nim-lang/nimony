# An exit handler may call `addExitProc`; the handler it adds is dropped.
import std/[exitprocs, syncio]

proc inner() =
  echo "inner"

proc outer() =
  echo "outer"
  addExitProc(inner)

proc first() =
  echo "first"

addExitProc(first)
addExitProc(outer)
echo "main"
