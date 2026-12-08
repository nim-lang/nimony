# A big block freed by another thread waits on its owner's shared list until
# the owner next makes a big allocation. `releaseFreePages` adopts that list
# first, so the owner gets those pages back to the OS without allocating.
{.feature: "lenientnils".}
import std/[assertions, syncio, rawthreads]

const
  Blocks = 32
  BlockSize = 1024 * 1024
  MB = 1024 * 1024

var blocks: array[Blocks, pointer]

proc freeThem(arg: pointer) {.nimcall.} =
  for i in 0..<Blocks: dealloc(blocks[i])

proc main =
  for i in 0..<Blocks:
    blocks[i] = alloc(BlockSize)
    zeroMem(blocks[i], BlockSize)
  let r0 = releaseFreePages()
  let free0 = getFreeMem()
  var t {.noinit.}: RawThread
  try: create(t, freeThem, nil)
  except: quit "cannot create thread"
  join t
  # The foreign frees are not this heap's free memory yet.
  assert getFreeMem() < free0 + Blocks * BlockSize
  let r1 = releaseFreePages()
  assert getFreeMem() >= free0 + Blocks * BlockSize
  assert r1 - r0 >= (Blocks - 2) * BlockSize
  # and the adopted chunks serve this thread's allocations again
  for i in 0..<Blocks:
    blocks[i] = alloc(BlockSize)
    zeroMem(blocks[i], BlockSize)
  for i in 0..<Blocks: dealloc(blocks[i])
  echo "foreign frees released"

main()

{.feature: "assumeSync".}  # test program: globals shared freely
