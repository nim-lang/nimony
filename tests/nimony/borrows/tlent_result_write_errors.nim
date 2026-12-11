# A `lent` result is a read-only borrow: no write goes through it, whatever
# the first argument is (#3426).

type Box = object
  data: seq[seq[int]]

func at(b: Box; i: int): lent seq[int] = b.data[i]

func first(b: var Box): var seq[int] = b.at(0)

proc main =
  var b = Box(data: @[@[1]])
  b.at(0).add 5

main()
