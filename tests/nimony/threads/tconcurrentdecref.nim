import std/[rawthreads, atomics, syncio, assertions]

# Every thread here holds its OWN counted reference to the same cell and drops
# it concurrently with the others. Exactly one free per object must happen: a
# leak (nobody frees) and a double free (two threads free) are both caught.
#
# This is what constrains `arcDec`'s uniquely-referenced fast path in
# `system/atomicarc`. Skipping the atomic RMW is only allowed when the ACQUIRE
# load proves the count is zero, i.e. that no other thread holds a reference;
# when it is not, the answer must come from the value the RMW itself returned.
# Deciding "who frees" from a separate load and discarding the RMW result is
# the nim-lang/threading#45 bug, where every participant drops the role at once
# and the object leaks. With NumThreads+1 owners per object, this test drives
# the contended path on every drop but the last.

type
  Payload = object
    id: int
  Obj = ref Payload

var freeCount: int = 0

func `=wasMoved`(x: var Payload) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
proc `=destroy`(p: Payload) {.sideEffect.} =
  discard atomicFetchAdd(freeCount, 1, moRelease)

const
  NumObjects = 2000
  NumThreads = 6
  Rounds = 3

type
  Arg = object
    refs: seq[Obj]

var
  go: bool = false
  args: array[NumThreads, Arg]

proc worker(p: pointer) =
  let a = cast[ptr Arg](p)
  while not atomicLoad(go, moAcquire):
    cpuRelax()
  a.refs.shrink(0)          # drop them all, as fast as possible

const
  CowStrings = 500
  CowLen = 64

type
  CowPairArg = object
    strs: seq[string]
  CowSharedArg = object
    strs: seq[string]
    tag: char

var
  cowGo: bool = false
  cowLeft: CowPairArg
  cowRight: CowPairArg
  cowShared: array[NumThreads, CowSharedArg]

proc cowReaderMutator(p: pointer) =
  let a = cast[ptr CowPairArg](p)
  while not atomicLoad(cowGo, moAcquire):
    cpuRelax()
  for i in 0 ..< a.strs.len:
    if (i and 1) == 0:
      prepareMutation(a.strs[i])
      for k in 0 ..< CowLen:
        assert a.strs[i][k] == 'a'
      a.strs[i][0] = 'X'
    else:
      a.strs[i][0] = 'X'
      for k in 1 ..< CowLen:
        assert a.strs[i][k] == 'a'

proc cowClobberOrDrop(p: pointer) =
  let a = cast[ptr CowPairArg](p)
  while not atomicLoad(cowGo, moAcquire):
    cpuRelax()
  for i in 0 ..< a.strs.len:
    if (i and 1) == 0:
      for k in 0 ..< CowLen:
        a.strs[i][k] = 'Z'
    else:
      a.strs[i] = ""
      var fill = newString(CowLen)
      for k in 0 ..< CowLen:
        fill[k] = '!'
      assert fill[0] == '!'

proc cowSharedMutator(p: pointer) =
  let a = cast[ptr CowSharedArg](p)
  let ch = a.tag
  while not atomicLoad(cowGo, moAcquire):
    cpuRelax()
  for i in 0 ..< a.strs.len:
    if (i and 1) == 0:
      prepareMutation(a.strs[i])
    a.strs[i][0] = ch
    assert a.strs[i][0] == ch
    for k in 1 ..< CowLen:
      assert a.strs[i][k] == 'm'

proc testCowMakeUnique() =
  # Two-owner COW race (`rc == 1`): one thread detaches via `prepareMutation`
  # or `[]=`, while the other owner mutates every byte in place or drops its
  # reference and reuses heap memory.
  for round in 1..Rounds:
    cowLeft.strs = @[]
    cowRight.strs = @[]
    for i in 0 ..< CowStrings:
      var s = newString(CowLen)
      for k in 0 ..< CowLen:
        s[k] = 'a'
      cowLeft.strs.add s
      cowRight.strs.add s
    atomicStore(cowGo, false, moRelease)
    var tA {.noinit.}: RawThread
    var tB {.noinit.}: RawThread
    try:
      create tA, cowReaderMutator, addr(cowLeft)
      create tB, cowClobberOrDrop, addr(cowRight)
    except:
      echo "error creating thread"
      quit 1
    atomicStore(cowGo, true, moRelease)
    tA.join()
    tB.join()
    for i in 0 ..< CowStrings:
      assert cowLeft.strs[i].len == CowLen
      assert cowLeft.strs[i][0] == 'X'
      assert cowLeft.strs[i][CowLen - 1] == 'a'
    cowLeft.strs.shrink(0)
    cowRight.strs.shrink(0)

  # Multi-owner COW race: NumThreads workers concurrently detach shared heap
  # strings (> 14 bytes) via `prepareMutation` and `[]=`.
  var seeds: seq[string] = @[]
  for i in 0 ..< CowStrings:
    var s = newString(CowLen)
    for k in 0 ..< CowLen:
      s[k] = 'm'
    seeds.add s
  for t in 0 ..< NumThreads:
    cowShared[t].strs = @[]
    cowShared[t].tag = char(ord('A') + t)
    for i in 0 ..< CowStrings:
      cowShared[t].strs.add seeds[i]
  seeds.shrink(0)
  atomicStore(cowGo, false, moRelease)
  var thr {.noinit.}: array[NumThreads, RawThread]
  try:
    for t in 0 ..< NumThreads:
      create thr[t], cowSharedMutator, addr(cowShared[t])
  except:
    echo "error creating thread"
    quit 1
  atomicStore(cowGo, true, moRelease)
  for t in 0 ..< NumThreads:
    thr[t].join()
  for t in 0 ..< NumThreads:
    let ch = char(ord('A') + t)
    for i in 0 ..< CowStrings:
      assert cowShared[t].strs[i][0] == ch
      assert cowShared[t].strs[i][CowLen - 1] == 'm'
    cowShared[t].strs.shrink(0)

proc main =
  var expected = 0
  for round in 1..Rounds:
    # `newSeq[Obj](n)` would fill the seq with `default(Obj)`, and a not-nil
    # ref has no default: the elements are appended instead.
    var mine: seq[Obj] = @[]
    for i in 0 ..< NumObjects:
      mine.add Obj(id: i)
    for t in 0 ..< NumThreads:
      args[t].refs = @[]
      for i in 0 ..< NumObjects:
        args[t].refs.add mine[i]    # counted copy
    atomicStore(go, false, moRelease)

    var thr {.noinit.}: array[NumThreads, RawThread]
    try:
      for t in 0 ..< NumThreads:
        create thr[t], worker, addr(args[t])
    except:
      echo "error creating thread"
      return
    atomicStore(go, true, moRelease)   # everybody drops at once...
    mine.shrink(0)                     # ...including this thread
    for t in 0 ..< NumThreads:
      thr[t].join()

    expected = expected + NumObjects
    let got = atomicLoad(freeCount, moAcquire)
    if got != expected:
      echo "round ", round, ": got ", got, " frees, expected ", expected,
           (if got < expected: " (leak)" else: " (double free)")
      quit 1
  testCowMakeUnique()
  echo "ok"

main()

{.feature: "assumeSync".}  # test program: globals shared freely
