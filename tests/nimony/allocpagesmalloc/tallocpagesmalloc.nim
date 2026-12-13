# `-d:nimAllocPagesViaMalloc` (see `nimony.args`): the allocator takes its
# pages from libc's `malloc` and gives them back with `free`. It did not compile.
import std / [syncio]

var s: seq[int] = @[]
for i in 0 ..< 1000: s.add i
# Past the largest big chunk (about 1 GiB), so it is a huge chunk, which
# `dealloc` returns at once through `free`. Only its first page is touched.
let p = alloc(1100 * 1024 * 1024)
cast[ptr int](p)[] = 7
echo s.len, " ", s[999], " ", cast[ptr int](p)[]
dealloc(p)
