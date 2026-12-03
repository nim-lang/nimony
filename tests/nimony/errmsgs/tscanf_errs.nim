## `scanf` checks each result variable against its directive by overload
## resolution (nimony#3305), and reports a mismatch at the variable.
import std / [strscans, syncio]

proc main =
  var i = 0
  var f = 0.0
  var s = ""
  var c = 'x'
  var b = false
  echo scanf("1 2.5 ab x", "$i $f $w $c", s, i, c, f)
  echo scanf("ff", "$h", b)
  echo scanf("abc:", "$*:", i)
  echo scanf("1 2.5 ab x", "$i $f $w $c", i, f, s, c) # fine

main()
