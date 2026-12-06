## nimony#3312: a `||<` loop whose body does not read the loop variable. The
## plugin declares the loop variable's replacement `pforI` `{.used.}`, as an
## ordinary `for` variable is exempt from the unused check.
import std / [parfor, syncio]

proc main =
  var x = newSeq[int](100)
  for i in 0 ||< 100:
    discard 1
  for _ in 0 ||< 100:
    discard 2
  for i in 0 ||< 100:
    x[i] = 1
  echo x[0] + x[99]

main()
