# std/oserrors on freestanding targets (std/os and std/dirs do not build there):
# POSIX hosts use their own errno table; wasm/standalone has no POSIX errno ABI
# and uses its own WASM codes, each ErrorCode's ordinal across 0..<N. Both legs
# of `wasmdiff` must agree, and each checks its own table. Nothing here reads
# errno or calls the OS.
import std/[syncio, assertions, oserrors]
when defined(standalone) or defined(wasm32):
  import std/errorcodes/errorcodes_wasm
elif defined(linux):
  import std/errorcodes/errorcodes_posix

when defined(standalone) or defined(wasm32):
  # Its own values: all of 0..<N, where N is the enum's value count.
  const N = ord(high(ErrorCode)) + 1
  for i in 0 ..< N:
    let c = wasmToErrorCode(int32(i))
    doAssert ord(c) == i, "wasm errorCode"
    doAssert errorCodeToWasm(c) == int32(i), "wasm code"
  doAssert wasmToErrorCode(int32(N)) == Failure, "wasm out of range"
  doAssert wasmToErrorCode(-1'i32) == Failure, "wasm negative"
elif defined(linux):
  # Linux keeps its real errno table; the standalone numbering is not its own.
  doAssert posixToErrorCode(0'i32) == Success
  doAssert posixToErrorCode(1'i32) == PermissionDenied
  doAssert errorCodeToPosix(PermissionDenied) == 13'i32
  doAssert posixToErrorCode(110'i32) == TimeoutError
  doAssert errorCodeToPosix(TimeoutError) == 110'i32
  doAssert posixToErrorCode(99999'i32) == Failure
  doAssert errorCodeToPosix(Failure) == 1'i32   # the "no errno" default

# osLastError is deliberately not printed (it depends on the target); the proc
# must merely compile and link.
let code = OSErrorCode(2'i32)
doAssert int32(code) == 2'i32
echo "errno table ok"
