# #3593: a negative size used to reach the allocator.

proc make(size: int): seq[int] = newSeq[int](size)

discard make(-1)
