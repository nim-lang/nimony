import std/[assertions, syncio]
import std/dynlib
from std/paths import path

var candidates = newSeq[string]()
libCandidates("libfoo(|.1|.2).so", candidates)
for c in candidates:
  echo c

let lib: LibHandle =
  when defined(windows):
    loadLib("kernel32.dll")
  else:
    loadLib()

assert lib != nil
when defined(windows):
  assert lib.symAddr("GetLastError") != nil
else:
  assert lib.symAddr("malloc") != nil

try:
  discard checkedSymAddr(lib, "nimony_dynlib_missing_symbol")
  echo "missing symbol did not raise"
except ErrorCode as e:
  assert e == IOError
  echo "missing symbol raised IOError"

unloadLib(lib)

let self = loadLib()
assert self != nil
unloadLib(self)
assert loadLibPattern("libnimony_definitely_missing(|.1).so") == nil
assert loadLib(path("libnimony_definitely_missing.so")) == nil
when defined(windows):
  let viaPath = loadLib(path("kernel32.dll"))
  assert viaPath != nil
  unloadLib(viaPath)
elif defined(linux) and not defined(android):
  let viaPath = loadLib(path("libc.so.6"))
  assert viaPath != nil
  unloadLib(viaPath)
echo "dynlib ok"
