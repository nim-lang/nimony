import std / syncio

proc io1() {.passive.} =
  echo "io"

proc main1() {.passive.} =
  echo "hello"
  let b {.used.} = delay io1()

main1()

proc io2(): int {.passive.} =
  echo "io"
  return 0

proc main2() {.passive.} =
  echo "hello"
  echo io2()

main2()

proc d() {.passive.} =
  echo "d"

proc io3() {.passive.} =
  let c {.used.} = delay()
  echo "afterYield"
  d()

proc main3() {.passive.} =
  echo "hello"
  io3()

main3()

proc main4() =
  io1()
main4()


func sum(a, b: int): int {.passive.} =
  return a + b

proc main5() {.passive.}=
  var res = sum(1, 2)
  echo "main5: ", res
main5()

proc main6() =
  var res = sum(1, 2)
  echo "main6: ", res
main6()

proc main7() =
  echo "main7: ", sum(4, 5)
main7()

# `delay` of a call through a variable of a `.passive` proc type
# (nimony-bugs-llms#912): a local, and a parameter that lives in the frame.
type P = proc (x: int) {.passive, nimcall.}
proc show(x: int) {.passive.} = echo "show ", x

proc delayLocal() {.passive.} =
  let pv: P = show
  complete delay(pv(5))
delayLocal()

proc delayParam(pv: P) {.passive.} =
  complete delay(pv(6))
delayParam(show)
