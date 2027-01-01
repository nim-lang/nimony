#
#           nifexec — Ctrl-C
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Ctrl-C as a call of a proc, for `nifexec run --repl` and the REPL itself.

when defined(windows):
  proc SetConsoleCtrlHandler(handler: pointer; add: int32): int32 {.
    stdcall, dynlib: "kernel32", importc.}

  var action: proc () {.nimcall, gcsafe, raises: [].}

  proc handler(event: uint32): int32 {.stdcall.} =
    ## In a thread of its own, one that Nim does not know.
    result = 0
    if event <= 1:            # Ctrl-C and Ctrl-Break, not the end of the console
      action()
      result = 1

  proc onCtrlC*(a: proc () {.nimcall, gcsafe, raises: [].}) =
    action = a
    # Whoever started us may have turned it off, and that is inherited.
    discard SetConsoleCtrlHandler(nil, 0)
    discard SetConsoleCtrlHandler(cast[pointer](handler), 1)    # cast: what the API asks for
else:
  import std / posix

  var action: proc () {.nimcall, gcsafe, raises: [].}

  proc handler(sig: cint) {.noconv.} = action()

  proc onCtrlC*(a: proc () {.nimcall, gcsafe, raises: [].}) =
    action = a
    signal(SIGINT, handler)
