# When a type is behind a seq or a ref, a reload cannot change it. The program moves
# its data itself: the new home is added beside the old one, one step carries
# everything over, and the next reload takes the old home away. (In the REPL one
# declares the type again, and the values are carried over by themselves.)
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

type Account = object
  name: string
  cents: int

var accounts: seq[Account] = @[]

proc open(name: string; amount: int) =
  accounts.add Account(name: name, cents: amount * 100)

proc show() =
  for a in accounts: echo a.name, " ", a.cents, " cents"

proc step() =
  if accounts.len == 0:
    open "Ada", 12
    open "Bob", 7
  show()

proc main() =
  while true:
    step()
    flushFile stdout
    sleep 20

main()
