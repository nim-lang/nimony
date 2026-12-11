# `nimony doc` parses with nifler: a proc-typed field in one `case` branch
# must not turn the next branch's field into a parameter
type
  Fun* = object
    case kind: bool
    of false: fun1: proc () {.closure.}
    of true: fun2: proc () {.nimcall.}

proc call*(f: Fun) = discard
