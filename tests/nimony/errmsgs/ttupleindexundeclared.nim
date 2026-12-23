# An error in a constant index is reported as written.

let t = (1, 2)
discard t[(if true: 0 else: zz)]
