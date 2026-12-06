# Type bound operators come with the value's type: `echo` finds `write`
# although this module does not import `mrefbound1`. An ordinary routine
# (`weight`) does not, exactly as in Nim; `ttypeboundref_hidden` pins that.
import std / syncio
import deps / mrefbound2

proc main =
  let t = makeTree()
  echo t
  echo makeNode()

main()
