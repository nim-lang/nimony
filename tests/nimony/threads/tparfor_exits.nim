import std / parfor

proc skipIteration() =
  for i in 0 ||< 10:
    if i == 5: continue

proc leaveRoutine() =
  for i in 0 ||< 10:
    while i == 5:
      return

proc leaveWithError() {.raises.} =
  for i in 0 ||< 10:
    if i == 5: raise Failure

proc caughtError() {.raises.} =
  for i in 0 ||< 10:
    try:
      if i == 5: raise Failure
    except ErrorCode:
      discard

proc inLoopHeader() =
  for i in 0 ||< 10:
    for j in 0 ..< (if i == 5: continue else: i):
      discard j
