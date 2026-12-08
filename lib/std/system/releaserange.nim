# Included by `osalloc` (and by the test of it). Pure arithmetic, no imports.

func releasableRange(start, len, osPage: int): (int, int) =
  ## The part of `[start, start+len)` that covers whole OS pages, as
  ## `(start, len)`; `len` is 0 when no whole page fits. `osPage` is a power of
  ## two. The allocator's `PageSize` is fixed at 4 KiB, but the kernel may use
  ## 16 KiB or 64 KiB pages, and `madvise` rounds its length up to those: the
  ## range must be clipped inward or the advice reaches into the next chunk.
  let mask = osPage - 1
  let first = (start + mask) and not mask
  let last = (start + len) and not mask
  if last > first: result = (first, last - first)
  else: result = (start, 0)
