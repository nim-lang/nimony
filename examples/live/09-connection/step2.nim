# A server and its client talk over one connection. What the server says changes
# while the line stays open: nobody has to connect or to log in again.
{.feature: "assumeSync".}   # only the server uses the global
import std / [syncio, os, socket, threadpool]

var name = ""               # who logged in

proc answer(request: string): string =
  if request.len > 5 and request[0] == 'I':
    name = request.substr(5)
  result = "hello " & name & ", welcome to version 2"

proc serve(door: sink Listener) {.passive.} =
  try:
    var line = door.accept()
    while true: line.writeLine answer(line.readLine())
  except: echo "the server lost the connection"

proc visit(port: uint16) {.passive.} =
  try:
    var line = connect("127.0.0.1", port)
    line.writeLine "I am Ada"
    while true:
      echo line.readLine()
      flushFile stdout
      sleep 20
      line.writeLine "anything new?"
  except: echo "the client lost the connection"

proc main() =
  initPool()
  try:
    let door = listen(0)
    let port = door.boundPort
    submit delay(serve(door))
    submit delay(visit(port))
  except: quit "cannot listen"
  while true: sleep 100

main()
