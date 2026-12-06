## A local the user declares in the body of a `||<` loop is checked like one
## in any other code: unused, it is reported.
import std / [parfor, syncio]

proc main =
  for i in 0 ||< 100:
    let unused = i
  echo "done"

main()
