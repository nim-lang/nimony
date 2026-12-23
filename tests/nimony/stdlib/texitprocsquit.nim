import std/[exitprocs, syncio]

proc bye() =
  echo "bye"

addExitProc(bye)

echo "before quit"
quit(3)
