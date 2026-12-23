# `-d:StandaloneHeapSize` (see `nimony.args`) gives the allocator a static
# arena instead of OS pages, sized by `-d:efiHeapSize`: 32 MiB here, so a
# 20 MiB seq fits. On a hosted CPU other than amd64 this did not compile.
import std / [syncio]

var big = newSeq[int](20 * 1024 * 1024 div sizeof(int))
big[big.len - 1] = 7
echo big.len * sizeof(int), " ", big[big.len - 1]
