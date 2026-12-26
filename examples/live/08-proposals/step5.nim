# Somebody proposes, the program judges: a person, a script or a model rewrites
# guess, reloads, and reads the exit code and the score. What took long to
# prepare is still there for the next proposal.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

var samples: seq[(float, float)] = @[]
var prepared = 0

proc guess(x: float): float =
  let q = x * x
  x * (1.0 - q / 6.0 * (1.0 - q / 20.0))

proc prepare() =
  ## Stands for minutes of loading. It happens once.
  prepared += 1
  for i in 0 .. 100:
    let x = float(i) / 100.0
    var y = x             # the sine of x
    var term = x
    for k in 1 .. 8:
      term = -term * x * x / float(2 * k * (2 * k + 1))
      y += term
    samples.add (x, y)

proc score(): int =
  ## The largest error in millionths.
  result = 0
  for (x, y) in samples:
    result = max(result, int(abs(guess(x) - y) * 1_000_000.0))

proc main() =
  while true:
    if samples.len == 0: prepare()
    echo "error ", score(), ", prepared ", prepared, " time"
    flushFile stdout
    sleep 20

main()
