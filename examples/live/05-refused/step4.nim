# A reload that cannot be done says why, and the program runs on as if nothing
# had been asked. Three tries fail here, the last one works.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

type Coin = ref object
  value: int

var purse: seq[Coin] = @[]

proc earn(): int =
  purse.add Coin(value: 5)
  result = 0
  for c in purse: result += c.value

proc main() =
  while true:
    echo "one: ", earn()
    flushFile stdout
    sleep 20

main()
