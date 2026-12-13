func foo(x: int) = discard
func foo(y: float) = discard
func bar(x: uint8) = discard

proc main =
  let foo: proc (x: uint8) = bar
  foo(123) # does not consider overloads, always matches local

main()
