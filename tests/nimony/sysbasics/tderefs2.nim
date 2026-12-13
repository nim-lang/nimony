func g(x: var int): var int =
  result = x

func foo =
  var s = 12
  let x {.used.} = g(s)

foo()


func g1(x: var int): var int =
  result = x

func g2(x: var int): var int =
  result = x

func foo1(x: int) =
  var x = x
  var s = g1(x)
  let y {.used.} = g2(s)
  let n {.used.} = g2(g1(x))

foo1(12)

func g21(x: var int): int =
  var m = x
  result = m
  result = x

proc g31[T](x: var T): T =
  result = x

proc g41[T](x: var T): var T =
  result = x

proc foo11(x: int) =
  var x = x
  let s1 {.used.} = g21(x)
  var s2 = g31(x)
  var s3 {.used.} = g41(s2)

foo11(12)
