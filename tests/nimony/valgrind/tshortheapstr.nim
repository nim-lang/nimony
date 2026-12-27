## A string that shrank keeps its heap block, and a private copy of it can be
## shorter than the inline prefix. Refreshing the prefix must stay inside it.
import std / syncio

proc shortCopy(a: string): string =
  ## A heap string of length 4 in a private block made for 5 chars.
  result = a
  result.setLen 4

proc main =
  var a = "a heap string, longer than the inline storage" & $1
  a.setLen 5

  var chars = shortCopy(a)
  chars.add ['x']
  echo chars

  var str = shortCopy(a)
  str.add "y"
  echo str

  var grown = shortCopy(a)
  grown.setLen 5
  echo grown.len, " ", grown[4] == '\0'

  echo a, " ", chars == "a hex", " ", str < chars

main()
