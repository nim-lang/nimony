# A job that fails is not lost. It waits until the bug is fixed, and is then done
# by the new code, with nothing to start again.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os, strutils]

var waiting = @["3 apples", "4 pears", "a dozen eggs", "5 plums"]
var total = 0

proc count(job: string): int =
  ## The number a job starts with, -1 if it has none.
  if job.startsWith("a dozen "): return 12
  result = 0
  for c in job:
    if c == ' ': return
    if c notin {'0'..'9'}: return -1
    result = result * 10 + (ord(c) - ord('0'))

proc work() =
  var failed: seq[string] = @[]
  for job in waiting:
    let n = count(job)
    if n < 0: failed.add job
    else: total += n
  waiting = failed

proc main() =
  while true:
    work()
    echo "total ", total, ", waiting ", waiting.len
    flushFile stdout
    sleep 20

main()
