# `open` when there is no memory for the `File` object: it must return false and
# close the handle again, not return true with a nil `File`.
#
# `-d:nimMaxHeap=1 -d:nimHardenOutOfMem` (see `nimony.args`) caps the heap and
# makes exceeding it recoverable. A `File` takes only 64 bytes, so `fill` first
# uses up the 1 MiB budget, hence the `.nojoin` sidecar.
{.feature: "lenientnils".}

import std / [syncio]

const
  Path = "README.md"
  PathRoom = 32 # for the UTF-16 copy of `Path` on Windows; a `File` needs more

type Block = object
  next: ptr Block

proc fill(): ptr Block =
  ## Allocates until even the smallest size is refused.
  result = nil
  var size = 1 shl 16
  while size >= sizeof(Block):
    let p = cast[ptr Block](alloc(size))
    if p == nil:
      size = size div 2
    else:
      p.next = result
      result = p

proc release(list: ptr Block) =
  var it = list
  while it != nil:
    let next = it.next
    dealloc it
    it = next

proc main() =
  var f = default(File)
  if not open(f, Path):
    echo "cannot open ", Path
    return
  when not defined(windows):
    let handle = getFileHandle(f)
  close f

  let room = alloc(PathRoom)
  let blocks = fill()
  dealloc room
  var g = default(File)
  let opened = open(g, Path)
  let isNil = g == nil
  release blocks
  echo "opened=", opened, " nil=", isNil

  # The lowest free descriptor is used, so it is the same one again.
  if open(f, Path):
    when defined(windows):
      echo "closed=true"
    else:
      echo "closed=", getFileHandle(f) == handle
    close f

main()
