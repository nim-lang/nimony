# A `when` that takes no branch has no value, also where one is needed
# (issue #3831).
proc f(x: int) = discard

let a = when false: 42
const b = when false: 42 elif false: 43

proc p =
  var c = when false: 42

f(when false: 42)

# as a statement it is fine
when false: f(1)
