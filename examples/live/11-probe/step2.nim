# Something is slow, but only in the program that has run for days. Put a probe
# into it, read it, and take it out again. Between the steps nothing restarts.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

var requests = 0

proc cost(request: int): int =
  ## Stands for the real work: every seventh request is a slow one.
  if request mod 7 == 3: 90 else: 1

var slow: seq[int] = @[]

proc handle(request: int): int =
  result = cost(request)
  if result > 50 and slow.len < 3:
    slow.add request mod 7
    if slow.len == 3: echo "slow ones, modulo 7: ", slow[0], " ", slow[1], " ", slow[2]

proc main() =
  while true:
    requests += 1
    discard handle(requests)
    echo "served ", requests
    flushFile stdout
    sleep 5

main()
