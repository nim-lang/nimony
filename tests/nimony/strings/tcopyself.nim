# An explicit `=copy` of a string to itself keeps the string.
import std/syncio

proc copyTo(dest: var string; src: ptr string) = `=copy`(dest, src[])

proc main =
  var s = "a string that lives on the heap " & $1
  let p = addr s
  copyTo(s, p)
  let other = "a string that lives on the heap " & $2
  echo s
  echo other
  copyTo(s, addr other)     # shared from here on
  copyTo(s, addr other)
  copyTo(s, p)
  echo s, " ", other
  var short = "short"
  copyTo(short, addr short)
  echo short
  copyTo(s, addr short)
  echo s, " ", other

main()
