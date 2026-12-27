import std/assertions

proc main() =
  var arr: array[3, int] = [1, 2, 3]
  var str: string = "hello"
  var cstr: cstring = "world"
  let x = arr[1]
  let xt {.used.}: int = x
  arr[1] = x
  let y = str[1]
  let yt {.used.}: char = y
  str[1] = y
  let z = cstr[1]
  let zt: char = z
  cstr[1] = zt

  var tup: tuple[a: int, b: string, c: bool] = (1, "hello", true)
  let t1 = tup[0]
  let t1t: int = t1
  tup[0] = t1t
  let t2 = tup[1]
  let t2t: string = t2
  tup[1] = t2t
  let t3 = tup[2]
  let t3t: bool = t3
  tup[2] = t3t

# `[]=` for BackwardsIndex (Nim 2 lib/system/indices.nim)
proc backwards() =
  var s = @[1, 2, 3]
  s[^1] = 7
  assert s[2] == 7
  var a = [1, 2, 3]
  a[^1] = 9
  assert a[2] == 9
  var a2: array[2..4, int] = [1, 2, 3]
  a2[^1] = 4
  assert a2[4] == 4
  var str = "abc"
  str[^1] = 'z'
  assert str == "abz"
  var oa = @[1, 2, 3]
  proc setLast(x: var openArray[int]) = x[^2] = 5
  setLast(oa)
  assert oa[1] == 5

backwards()
