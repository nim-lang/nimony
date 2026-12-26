# When a type is behind a seq or a ref, a reload cannot change it. The program moves
# its data itself: the new home is added beside the old one, one step carries
# everything over, and the next reload takes the old home away. (In the REPL one
# declares the type again, and the values are carried over by themselves.)
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

type Purse = object
  name: string
  cents: int

var purses: seq[Purse] = @[]

proc open(name: string; amount: int) =
  purses.add Purse(name: name, cents: amount * 100)

proc show() =
  for p in purses: echo p.name, " ", p.cents, " cents"

proc step() =
  if purses.len == 0:
    open "Ada", 12
    open "Bob", 7
  show()

proc main() =
  while true:
    step()
    flushFile stdout
    sleep 20

main()
