# An answer computed by old code does not change by itself. This program keeps its
# questions, too, and which rules answered: when the rules change it asks again what
# the old ones decided and shows what is decided differently now.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

const rules = 1        # count this up with every change of allowed

type Case = object
  age, amount: int
  allowed: bool
  by: int              # the rules that decided

var cases: seq[Case] = @[]

proc allowed(age, amount: int): bool =
  age >= 18 and amount <= 100

proc decide(age, amount: int) =
  cases.add Case(age: age, amount: amount, allowed: allowed(age, amount), by: rules)

proc review(): bool =
  ## Ask some again, a few per round, so that no round takes long. Whether there were any.
  var asked = 0
  var changed = 0
  for c in mitems(cases):
    if c.by != rules and asked < 10:
      let now = allowed(c.age, c.amount)
      asked += 1
      if now != c.allowed:
        changed += 1
        echo "age ", c.age, ", amount ", c.amount, ": ", c.allowed, " -> ", now
        c.allowed = now
      c.by = rules
  result = asked > 0
  if result: echo "rules ", rules, ": asked ", asked, " again, ", changed, " changed"

proc step() =
  if review(): discard
  elif cases.len < 40: decide(10 + cases.len, cases.len * 5)
  else: echo cases.len, " cases, rules ", rules

proc main() =
  while true:
    step()
    flushFile stdout
    sleep 10

main()
