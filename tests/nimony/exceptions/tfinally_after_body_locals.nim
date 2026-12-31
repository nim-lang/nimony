# The locals of a `try` body are destroyed when control leaves the body, before
# the `finally` runs, on every way out.
{.feature: "canraise".}
import std/syncio

type
  Res = object
    s: string
  Boom = ref object of Exception

proc `=destroy`(r: Res) =
  if r.s.len > 0: echo "  close ", r.s
  `=destroy`(r.s)
proc `=wasMoved`(r: var Res) = `=wasMoved`(r.s)
proc `=copy`(dest: var Res; src: Res) {.error.}

proc open(s: string): Res = Res(s: s)
proc fail(x: int): int {.raises.} =
  if x > 0: raise ValueError
  result = 0

type Way = enum End, Return, Break, Continue, Raise, Leave

proc ways(w: Way): string {.raises.} =
  result = "none"
  var again = false
  while true:
    if again: break
    again = true
    block named:
      try:
        var a {.used.} = open("a")
        try:
          var b = open("b")
          case w
          of End: discard
          of Return: return b.s & "!"
          of Break: break
          of Continue: continue
          of Raise: discard fail(1)
          of Leave: break named
        finally:
          var f {.used.} = open("in finally")
          echo "  inner finally"
      finally:
        echo "  outer finally ", result
    echo "  after block"

for w in End..Leave:
  echo w
  try:
    let r = ways(w)
    echo "  -> ", r
  except: echo "  caught"

proc handlerExits(w: Way) {.raises.} =
  try:
    var a {.used.} = open("a")
    discard fail(1)
  except:
    var h {.used.} = open("h")
    if w == Return: return
    if w == Raise: raise
  finally:
    echo "  finally"

for w in [End, Return, Raise]:
  echo "handler ", w
  try: handlerExits(w)
  except: echo "  caught"

proc deferred(early: bool) =
  var x = open("x")
  defer: echo "  defer 1 ", x.s
  var y = open("y")
  defer: echo "  defer 2 ", y.s
  var z {.used.} = open("z")
  if early: return
  echo "  body"

echo "defer"
deferred(true)
deferred(false)

# the error in flight survives a `finally` that raises and catches
proc inFlight() {.raises: Boom.} =
  try:
    var a {.used.} = open("a")
    raise Boom(msg: "first")
  finally:
    try: raise Boom(msg: "second")
    except Boom: echo "  finally caught"

echo "ref error"
try: inFlight()
except Boom as e: echo "  ", e.msg

# The code is read before the locals it comes from are gone and before the
# `finally` changes them.
proc codeOfLocal() {.raises.} =
  try:
    var codes = @[ValueError, IndexError]
    raise codes[0]
  finally: echo "  finally"
proc codeChanged() {.raises.} =
  var code = ValueError
  try: raise code
  finally: code = IndexError

echo "raise code"
try: codeOfLocal()
except ErrorCode as e: echo "  ", e
try: codeChanged()
except ErrorCode as e: echo "  ", e

# a pragma block around the `try` is no scope
proc inPragmaBlock(early: bool) =
  {.keepOverflowFlag.}:
    try:
      var b {.used.} = open("b")
      if early: return
      echo "  body"
    finally: echo "  finally"
    block named:
      var c {.used.} = open("c")
      if not early: break named
      echo "  unreachable"
  echo "  after"

echo "pragma block"
inPragmaBlock(true)
inPragmaBlock(false)
