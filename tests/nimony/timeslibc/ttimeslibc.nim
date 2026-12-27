## Regression test: std/times and std/monotimes compile under -d:useLibc and
## local-time conversion round-trips.

import std/[assertions, envvars, syncio, times, monotimes]

block:
  let t = fromUnix(1_700_000_000'i64)
  let a = local(t)
  let b = local(t)     # second call takes the already-initialised tz path
  assert a.toTime() == t
  assert b.toTime() == t
  assert a.offsetEast == b.offsetEast
  assert utc(t).year == 2023

# `localtime_r` fills in all of C's `struct tm`. The native and LLVM backends
# take the layout from Nim's declaration, which once lacked four fields: the
# call wrote past the variable, and `isDst` was read from `tm_wday`.
when not defined(windows):   # the CRT's `_tzset` does not see `putEnv`
  try:
    putEnv("TZ", "NZST-12")
  except:
    assert false
  let nz = local(fromUnix(1_700_000_000'i64))   # a Wednesday there
  assert nz.offsetEast == 12 * 3600
  assert not nz.isDst
  assert nz.monthday == 15'i32
  assert nz.hour == 10'i32

block:
  let x = getMonoTime()
  let y = getMonoTime()
  assert x <= y

echo "ok"
