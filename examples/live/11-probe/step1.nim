# Something is slow, but only in the program that has run for days. Put a probe
# into it, read it, and take it out again. Between the steps nothing restarts.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

var requests = 0

proc cost(request: int): int =
  ## Stands for the real work: every seventh request is a slow one.
  if request mod 7 == 3: 90 else: 1

proc handle(request: int): int =
  result = cost(request)

proc main() =
  while true:
    requests += 1
    discard handle(requests)
    echo "served ", requests
    flushFile stdout
    sleep 5

main()
