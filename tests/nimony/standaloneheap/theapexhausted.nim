# A request the static arena (32 MiB, see `nimony.args`) cannot hold ends the
# program with "out of memory" on stderr, not a silent abort. On POSIX SIGABRT
# is ignored so that `cAbort` ends with its `_exit` fallback and the shell
# running the test adds no "Aborted" line of its own to the output.
when defined(posix):
  proc cSignal(sig: cint; handler: pointer): pointer {.importc: "signal", header: "<signal.h>".}
  discard cSignal(6, cast[pointer](1)) # SIGABRT, SIG_IGN

var huge = newSeq[int](64 * 1024 * 1024 div sizeof(int))
huge[huge.len - 1] = 7
