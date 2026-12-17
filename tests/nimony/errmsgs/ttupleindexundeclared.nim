# A constant `if` folds to the branch taken, but an error in a branch not
# taken is still reported, as written.

let t = (1, 2)
discard t[(if true: 0 else: zz)]

when (if true: true else: yy):
  discard
