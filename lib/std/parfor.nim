# (c) 2026 Andreas Rumpf
## Structured data parallelism: `for i in a ||< b: x[i] = f(input[i])`.
##
## **Experimental.** The static race rules below are a best effort, not a
## proof: `derefs` checks the loop body for each variable it shares (see
## `||<`). A body that reaches shared state another way — through a
## routine declared before the loop, a `ref`, a `ptr`, a global — is not
## caught. The rules, and the syntax, may still change.
##
## The `||<` iterator is a for-loop *plugin*: at sem time the plugin rewrites
## the loop into a set of chunk runners submitted to the shared
## `std/threadpool` worker pool plus a structured join at the loop's closing.
## The join *is* the loop end -- there is no `spawn`, no `Flowvar`, no handle,
## and, for a body within the static race rules, no data race.
##
## A chunk runner is a `.passive` coroutine, so an iteration that performs I/O
## *parks* its worker instead of pinning it -- the parallel `for` therefore
## covers I/O-bound maps, not just CPU-bound ones.
##
## This module provides the runtime the lowering targets; see `deps/parfor.nim`
## for the plugin that emits calls into it.

{.feature: "lenientnils".}

import std / [atomics, threadpool]
from ioring/core/types import monoNow, afterMs, never, `<`

type
  Workload* = enum
    ## A hint about a parallel `for` body's typical cost, so the join can pick
    ## the right waiting strategy. It is a hint, not a contract — any value stays
    ## correct; it only affects how the joining thread spends its time.
    MixedBound   ## may do both CPU and I/O (the safe default): help-drain *and*
                 ## poll I/O while waiting.
    CpuBound     ## pure compute, never parks on I/O: help-drain only, skip the
                 ## I/O poll (no wasted syscalls; chunks never park).
    IoBound      ## dominated by I/O waits: currently treated like `MixedBound`;
                 ## reserved for finer-grained, poll-heavy handling later.

  ParJoin* = object
    ## Completion barrier for one parallel-for loop. `remaining` counts chunk
    ## runners that have not yet finished; each runner decrements it on
    ## completion and the joining thread waits for it to reach zero.
    remaining*: int   ## accessed atomically

# --- one-time pool bootstrap ----------------------------------------------
#
# `||<` shares the process-wide `std/threadpool.initPool()`. initPool is
# a lazy singleton so subsequent calls are a no-op.

proc ensureParPool*() =
  ## Start the worker pool the first time a parallel `for` runs (idempotent —
  ## `defaultPool()` is itself a lazy singleton, so subsequent calls, from
  ## this module or any other caller of `defaultPool()`, are a no-op).
  initPool()

# --- range chunking --------------------------------------------------------

func parIterCount*(a, b, step: int): int =
  ## Number of iterations of the exclusive strided range `a, a+step, …, < b`.
  ## Zero for an empty range or a non-positive `step`.
  if step <= 0 or b <= a: return 0
  result = (b - a - 1) div step + 1

proc parGrain*(iters, chunkSize: int): int =
  ## Iterations per chunk. A positive `chunkSize` is honoured (the programmer
  ## tunes it to the body's cost-per-iteration), but coarsened up if it would
  ## need more than `ParMaxChunks` runners — so a tiny grain over a huge range
  ## stays pool-scheduled instead of spilling onto the submitting thread. `0`
  ## derives a grain that yields about `ParDefaultChunks` chunks (one per
  ## worker), adapting to the machine. Always `>= 1` for a non-empty range, so a
  ## chunk is never empty.
  let
    ParDefaultChunks = workerCount
      ## Default number of chunks when the `||<` loop does not pass an explicit
      ## `chunkSize`. One chunk per worker keeps scheduling overhead low while
      ## saturating the pool.
    ParMaxChunks = workerCount * StripeSize
      ## Soft ceiling on concurrent chunk runners, = the pool queue capacity.
      ## `submit` is non-lossy (it caller-runs once the queue is full), so going
      ## over this no longer deadlocks — but the excess chunks would then run
      ## inline on the submitting thread, serialising them. Capping the chunk
      ## count here keeps every chunk genuinely pool-scheduled; `parGrain`
      ## coarsens a too-fine grain to stay within it.
  if iters <= 0: return 0
  # Smallest grain that keeps `ceil(iters/grain) <= ParMaxChunks`.
  let minGrain = (iters + ParMaxChunks - 1) div ParMaxChunks   # ceil
  if chunkSize > 0:
    result = max(chunkSize, minGrain)
  else:
    result = (iters + ParDefaultChunks - 1) div ParDefaultChunks   # ceil

func parChunkCount*(iters, grain: int): int =
  ## Number of `grain`-sized chunks needed to cover `iters` iterations,
  ## `ceil(iters / grain)`.
  if iters <= 0 or grain <= 0: return 0
  result = (iters + grain - 1) div grain   # ceil

func parChunkLo*(grain, k: int): int =
  ## First iteration index (inclusive) of chunk `k`: `k * grain`. Chunks are
  ## fixed-size half-open `[lo, hi)` ranges over the *iteration-index* space; the
  ## chunk runner maps each index `j` back to the value `a + j*step`.
  k * grain

func parChunkHi*(iters, grain, k: int): int =
  ## One past the last iteration index of chunk `k`: `min((k+1)*grain, iters)`
  ## (the final chunk is short when `grain` does not divide `iters`).
  let hi = (k + 1) * grain
  result = if hi < iters: hi else: iters

# --- join lifecycle --------------------------------------------------------

proc parBegin*(j: var ParJoin; chunks: int) =
  ## Arm the join for `chunks` outstanding runners. Call before submitting.
  atomicStore(j.remaining, chunks)

proc parChunkDone*(j: ptr ParJoin) =
  ## Signal that one chunk runner has finished. Called at the tail of every
  ## chunk runner the plugin emits.
  discard atomicFetchSub(j.remaining, 1, moAcquireRelease)

const JoinGraceMs = 50
  ## How long an idle joiner spins before it uses `passiveWait`, which notices
  ## the last chunk later than a spin does: a short join must not pay for that.

proc parWait*(j: var ParJoin; workload = MixedBound) =
  ## Block until every chunk runner has finished. While waiting the thread acts
  ## as a temporary worker: it first *helps* drain pool tasks (`poolHelp`) so a
  ## chunk body that opens its own `||<` (recursive fork-join) keeps making
  ## progress instead of deadlocking. When there is no CPU work to run it *polls
  ## I/O* (`poolPollIo`) so a join whose chunks are all parked on I/O still
  ## advances them — without that, nested joins where every worker is waiting
  ## would deadlock with no thread left polling the event loop.
  ##
  ## `CpuBound` skips the I/O poll: such chunks never park, so there is nothing
  ## in the event loop and the joiner just spins for the in-flight CPU work.
  ## The others spin only for `JoinGraceMs` and then wait like `passiveWait`.
  var idle = 0
  var graceEnd = never
  while atomicLoad(j.remaining, moAcquire) > 0:
    if not poolHelp() and workload != CpuBound:
      # `gReactor`, not `poolPollIo`: the latter is only the do-nothing default
      # the pool starts with. `std/ioring` installs the real backend poller into
      # `gReactor`, so calling `poolPollIo` here would silently never advance any
      # parked I/O and this loop would spin forever.
      if idle < 1024 or monoNow() < graceEnd:
        discard reactorPoll(0.cint)
        inc idle
        # The clock is read only from here on: a fine-grained join ends sooner.
        if idle == 1024: graceEnd = afterMs(JoinGraceMs)
      else:
        passiveWait()

proc parSubmit*(c: Continuation; hint = 0) {.inline.} =
  ## Hand a chunk runner's continuation to the worker pool. Re-exported so the
  ## `||<` plugin only needs symbols visible through `import std/parfor`.
  ##
  ## **`hint` is deliberately ignored — do not "fix" this.** The plugin passes
  ## the chunk number, and spreading chunks across stripes by it sounds like the
  ## better scheduling decision. It is much worse, because it changes which
  ## `threadpool.submit` runs: any hint but `-1` takes the shared stripe and one
  ## lock acquisition per chunk, while `-1` on a worker stages the chunk on that
  ## worker's private ring and hands a whole batch over on its next cycle. A
  ## nested `||<` submits its chunks from inside workers, so every level of a
  ## fork-join pays that lock, and the workers end up stuck on it rather than
  ## running the work.
  ##
  ## Measured (blackmius, nim-lang/nimony#2390, and reproduced here on a
  ## `dfs(8, 8)` recursive `||<`, 16.7M chunks): passing the hint 7.7s, `-1`
  ## 0.87s — a 9x difference, and his profile showed one worker having handled
  ## 113k of 114M tasks. Passing it only from non-workers (the main thread,
  ## which cannot stage) does not recover it either: 3.0s, because the main
  ## thread is a full participant through `parWait`'s `poolHelp` and its locked
  ## submissions contend with every worker. On a flat top-level `||<` — the case
  ## the spread was supposed to help — the two are indistinguishable (45ms
  ## either way) at fine grain. At coarse grain they are not (#2825): with
  ## every chunk on stripe 0, `BulkSize` claims cap the engaged lanes, so
  ## `submit` rotates hint-less submissions from a foreign thread that is not
  ## itself running a pool task. Helpers keep the single-stripe targeting.
  ##
  ## The parameter stays because the chunk number is the plugin's to say and a
  ## future scheduler may want it; what it is not is a stripe index.
  submit(c, -1)

iterator `||<`*(a, b: int; step: Positive = 1; chunkSize = 0;
                workload = MixedBound): int {.plugin: "deps/parfor".}
  ## **Experimental**, see the module's documentation.
  ##
  ## Parallel range `for` loop. `for i in a ||< b: x[i] = f(input[i])` runs the
  ## body for every `i` in the *exclusive* range `a ..< b` across the worker
  ## pool, joining at the loop's closing: it yields `a, a+step, …, < b`.
  ## `step` is the iteration stride (default 1).
  ##
  ## `chunkSize` is the grain: how many iterations each parallel runner handles.
  ## Tune it to the body's cost-per-iteration (a property you know) rather than
  ## the worker count (which varies between machines); the number of runners
  ## falls out as `ceil(iters / chunkSize)`. `0` (the default) derives a grain
  ## giving about one chunk per worker. Pass it by name to skip `step`:
  ## `for i in `||<`(a, b, chunkSize = 64): …`.
  ##
  ## `workload` hints at the body's typical cost (`MixedBound` / `CpuBound` /
  ## `IoBound`) so the join can wait efficiently — e.g. `CpuBound` skips the I/O
  ## poll. It is a hint only; every value is correct. Pass it by name:
  ## `for i in `||<`(0, n, workload = CpuBound): …`.
  ##
  ## Every outer variable `x` the body names is shared by the chunks. The body
  ## may write it only element-wise, at `x[i]` or `x[i ± const]` with one
  ## offset, through built-in indexing or a `.linear` accessor (so a `seq` or
  ## an array can be written, a `string` cannot: its `[]=` copies a shared
  ## buffer); and once `x` is written, the body may read no other element of
  ## it. A variable it does not write it may read freely. The plugin in
  ## `deps/parfor.nim` performs the rewrite and leaves the check to `derefs`
  ## (`{.linearObligation.}`).
