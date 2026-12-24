import std/syncio

type Greeter = object
  name: string

proc greet(g: Greeter; times: int) {.passive.} =
  for i in 1..times:
    echo "hello ", g.name, " ", i

proc count[T](xs: seq[T]) {.passive.} =
  echo "items: ", xs.len

proc parent() {.passive.} =
  let task = spawn count(@["a", "b"])
  echo "parent goes on"
  complete task

let task = spawn greet(Greeter(name: "Nim"), 2)
echo "not started yet"
complete task
complete spawn(count(@[7]))
complete spawn Greeter(name: "method call").greet(1)
parent()
