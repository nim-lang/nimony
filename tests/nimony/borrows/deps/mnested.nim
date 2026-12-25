type
  Item* = object
    name*: string
    kids*: seq[Item]

proc item*(n: Item; i: int): var Item = n.kids[i]

proc itemOrGrandchild*(n: Item; deep: bool): var Item =
  if deep: result = n.kids[0].kids[0]
  else: result = n.kids[0]
