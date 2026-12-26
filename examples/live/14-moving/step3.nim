# When a type is behind a seq or a ref, a reload cannot change it. The program moves
# its data itself: the new home is added beside the old one, one step carries
# everything over, and the next reload takes the old home away. (In the REPL one
# declares the type again, and the values are carried over by themselves.)
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

type Account = object
  name: string
  euros: int

var accounts: seq[Account] = @[]

type Purse = object
  name: string
  cents: int

var purses: seq[Purse] = @[]

proc move() =
  for a in accounts: purses.add Purse(name: a.name, cents: a.euros * 100)
  echo "moved ", accounts.len
  accounts.setLen 0

proc open(name: string; amount: int) =
  purses.add Purse(name: name, cents: amount * 100)

proc show() =
  for p in purses: echo p.name, " ", p.cents, " cents"

proc step() =
  if accounts.len > 0: move()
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
