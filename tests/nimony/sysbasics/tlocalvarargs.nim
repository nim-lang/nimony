# `{.varargs.}` on a routine or proc type that is semchecked once (not at
# module level) used to leave the hidden varargs parameter unnamed.
import std/syncio

type
  Snprintf = proc (buf: pointer; n: csize_t; f: cstring): cint {.cdecl, varargs.}

# `snprintf` returns the length of the formatted text
proc snprintf(buf: pointer; n: csize_t; f: cstring): cint {.importc: "snprintf", cdecl, varargs.}

proc localImportc() =
  proc localSnprintf(buf: pointer; n: csize_t; f: cstring): cint {.importc: "snprintf", cdecl, varargs.}
  var buf = default(array[16, char])
  echo "local importc ", localSnprintf(addr buf, csize_t sizeof(buf), "%d", 1)

proc localBody() =
  var calls = 0
  func ignore(f: cstring) {.varargs.} = discard
  ignore("x", 2)
  inc calls
  let lit = func (f: cstring) {.varargs.} = discard
  lit("y", 3)
  inc calls
  echo "local body ", calls

proc nested() =
  proc inner() =
    proc nestedSnprintf(buf: pointer; n: csize_t; f: cstring): cint {.importc: "snprintf", cdecl, varargs.}
    var buf = default(array[16, char])
    echo "nested ", nestedSnprintf(addr buf, csize_t sizeof(buf), "%d", 333)
  inner()

proc localProcVar() =
  var p: proc (buf: pointer; n: csize_t; f: cstring): cint {.cdecl, varargs.} = snprintf
  var buf = default(array[16, char])
  echo "local proc var ", p(addr buf, csize_t sizeof(buf), "%d", 4444)

localImportc()
localBody()
nested()
localProcVar()

var buf = default(array[16, char])
var g: proc (buf: pointer; n: csize_t; f: cstring): cint {.cdecl, varargs.} = snprintf
echo "toplevel proc var ", g(addr buf, csize_t sizeof(buf), "%d", 55555)
let t: Snprintf = snprintf
echo "toplevel proc type ", t(addr buf, csize_t sizeof(buf), "%s", cstring"abcdef")

# a parameter spelled like the hidden varargs parameter is an ordinary one
proc namedVanon(vanon: cstring) {.varargs.} = echo vanon, " 7"
namedVanon("vanon", 7)
