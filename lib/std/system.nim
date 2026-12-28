## System module for Nimony

{.feature: "lenientnils".}
{.feature: "staticContracts".}
{.feature: "assumeSync".}

include "system/basic_types"

iterator unpack*(): untyped {.magic: Unpack.}

func unpackToCall(fn: untyped) {.magic: Unpack.}

const
  isMainModule* {.magic: "IsMainModule".}: bool = false
  Inf* {.magic: "Inf".}: float64 = 0.0
    ## Contains the IEEE floating point value of positive infinity.
  NegInf* {.magic: "NegInf".}: float64 = 0.0
    ## Contains the IEEE floating point value of negative infinity.
  NaN* {.magic: "NaN".}: float64 = 0.0
    ## Contains an IEEE floating point value of *Not A Number*.
    ##
    ## Note that you cannot compare a floating point value to this value
    ## and expect a reasonable result - use the `isNaN` or `classify` procedure
    ## in the `math module <math.html>`_ for checking for NaN.

func `[]`*[T: tuple](x: T, i: int): untyped {.magic: "TupAt".}
func `[]`*[I, T](x: array[I, T], i: I): var T {.magic: "ArrAt".}
func `[]`*[I, T; J: SomeInteger](x: array[I, T], i: J): var T {.magic: "ArrAt".}
  ## Any integer indexes an array by ordinal value, relative to the array's own
  ## index range; never via the 0-based openArray `[]` (nim-lang/nimony#2750).
func `[]`*(x: cstring, i: int): var char {.magic: "Pat".}
func `[]`*[T](x: ptr UncheckedArray[T], i: int): var T {.magic: "Pat".}
func `[]`*[T](x: UncheckedArray[T], i: int): var T {.magic: "Pat".}
template `[]=`*[T: tuple](x: T, i: int, elem: typed) =
  (x[i]) = elem
template `[]=`*[I, T](x: array[I, T], i: I; elem: T) =
  (x[i]) = elem
template `[]=`*[I, T; J: SomeInteger](x: array[I, T], i: J; elem: T) =
  (x[i]) = elem
template `[]=`*(x: cstring, i: int; elem: char) =
  (x[i]) = elem
template `[]=`*[T](x: ptr UncheckedArray[T], i: int; elem: T) =
  (x[i]) = elem
template `[]=`*[T](x: UncheckedArray[T], i: int; elem: T) =
  (x[i]) = elem

func `[]`*[T](x: ptr T): var T {.magic: "Deref", noSideEffect.}
func `[]`*[T](x: ref T): var T {.magic: "Deref", noSideEffect.}
template `[]=`*[T](x: ptr T, val: T) =
  (x[]) = val
template `[]=`*[T](x: ref T, val: T) =
  (x[]) = val

include "system/arithmetics"

include "system/comparisons"

func old*(x: int): int {.semantics: "old".} = x
  ## The value `x` had when the routine was *entered*. Meaningful only inside an
  ## `.ensures`, which is never evaluated at run time — it is how a routine that
  ## mutates a `var` parameter states what the mutation leaves alone:
  ## `ensures: s.len == old(s.len)`.

func defined*(x: untyped): bool {.magic: Defined.}
  ## Checks whether the symbol named by `x` is defined (typically via `-d:name` or `define`).
func declared*(x: untyped): bool {.magic: Declared.}
  ## Checks whether the symbol named by `x` is declared in the current scope.

func astToStr*[T](x: T): string {.magic: AstToStr.}
  ## Converts the AST of `x` into a string representation. This is very useful
  ## for debugging.

func compiles*(x: untyped): bool {.magic: Compiles.}
  ## Special compile-time procedure that checks whether `x` can be compiled
  ## without any semantic error.

func `static`*(x: untyped): untyped {.magic: Static.}
  ## Evaluates `x` at compile time, like a `const` initializer, and yields its
  ## value: `static(fib(10))`. The only way to pass an arbitrary call to a
  ## `static` parameter; compile-time evaluation is never implicit.
  ## This can be used to check whether a type supports some operation:
  ##   ```nim
  ##   when compiles(3 + 4):
  ##     echo "'+' for integers is available"
  ##   ```


include "system/formatint"

func `$`*(b: bool): string =
  if b: "true" else: "false"

func `$`*[T: enum](x: T): string {.magic: "EnumToStr", noSideEffect.}
  ## Converts an enum value to a string.

type Stringable* = concept
  ## A type that can be rendered as a `string` via the `$` operator. Generic
  ## code that stringifies an abstract type parameter `T` should constrain it
  ## with `[T: Stringable]`, since nimony binds generic bodies eagerly.
  func `$`(x: Self): string

func addr*[T](x: T): ptr T {.magic: "Addr", noSideEffect.}
  ## Returns the address of `x`.
func unsafeAddr*[T](x: T): ptr T {.magic: "Addr", noSideEffect.}

func sizeof*[T](x: typedesc[T]): int {.magic: "SizeOf", noSideEffect.}
  ## Returns the size of type `T` in bytes.
func nimCanFormCycles[T](x: typedesc[T]): bool {.magic: "CanFormCycles", noSideEffect.}
  ## For `seq`'s collector fence; the public one is `typetraits.canFormCycles`.

template sizeof*[T](_: T): int =
  ## Returns the size in bytes of the type of the given value.
  sizeof(T)

func `=destroy`*[T](x: T) {.magic: "Destroy", noSideEffect.}
func `=dup`*[T](x: T): T {.magic: "Dup", noSideEffect.}
func `=copy`*[T](dest: var T; src: T) {.magic: "Copy", noSideEffect.}
func `=wasMoved`*[T](x: var T) {.magic: "WasMoved", noSideEffect.}
func `=sink`*[T](dest: var T; src: T) {.magic: "SinkHook", noSideEffect.}
func `=trace`*[T](x: var T; env: pointer) {.magic: "Trace", noSideEffect.}

func ensureMove*[T](x: T): T {.magic: "EnsureMove", noSideEffect.}
  ## Hint for the compiler to treat `x` as a moved-from value where applicable.

template len*[I, T](x: typedesc[array[I, T]]): int =
  ## Returns the length of an array type.
  ## This is roughly the same as `high(T)-low(T)+1`.
  high(array[I, T]).int - low(array[I, T]).int + 1
template len*[I, T](x: array[I, T]): int =
  ## Returns the length of an array.
  ## This is roughly the same as `high(T)-low(T)+1`.
  len(array[I, T])

func swap*[T](x, y: var T) {.inline, nodestroy.} =
  ## Swaps two values bitwise without invoking `=sink`, `=copy`, or `=dup`.
  let tmp = x
  x = y
  y = tmp

template `in`*(x, y: untyped): untyped =
  contains(y, x)

template `notin`*(x, y: untyped): untyped =
  not contains(y, x)

func `is`*[T, S](x: T, y: S): bool {.magic: "Is", noSideEffect.}
  ## True if `x` has exactly type `S` (compile-time check).
template `isnot`*(x, y: untyped): untyped =
  not (x is y)

include "system/iterators"
include "system/defaults"

func move*[T: HasDefault](x: var T): T {.nodestroy, inline, noSideEffect.} =
  ## Moves `x` out: returns its value and resets `x` to `default(T)`.
  ##
  ## Unlike the moves the compiler inserts for a last use, which only run
  ## `=wasMoved` and so leave `x` in whatever state its type's `=wasMoved`
  ## produces, `move` gives `x` a known value: after `let y = move(x)`, `x`
  ## can be used like a freshly declared variable. Code that does not need
  ## that, because it overwrites or discards `x` anyway, can write
  ## `result = x; =wasMoved(x)` in a `.nodestroy` routine instead.
  result = x
  x = default(T)

include "system/countbits_impl"
include "system/setops"

include "system/ctypes"

when defined(embedded):
  # The console of a bare-metal image, and its `exit`. Included before `exits`,
  # which uses it, and only on the target that has no OS to ask instead. x86 has
  # no semihosting; QEMU's debug devices give it the same two primitives.
  when defined(nimOsModule): include "$OS"   # `--os:PATH` names it
  elif defined(amd64): include "system/x86debug"
  else:
    include "system/semihosting"

include "system/exits"
include "system/atomintrin"
include "system/memory"

template linear*() {.pragma.}
  ## Marks an indexed accessor (`[]=`, or a `var T`-returning `[]`) as *linear*:
  ## for distinct keys it yields distinct, non-aliasing, stable locations and
  ## never invalidates a previously obtained location. `std/parfor`'s `||<` uses
  ## this to allow parallel `c[i] = …` writes. `seq`/array indexing is linear;
  ## `Table` indexing is not (it may rehash and relocate other slots).

const MaxContainerLen* = high(int) div 2
  ## No seq, string or openArray is longer than this: the allocator refuses
  ## to grow one past it, and an openArray view that would be longer is empty.
  ## It is what makes `i + n.len` provably wrap-free for an index `i < s.len`:
  ## the sum of two such lengths is at most `high(int) - 1`. It costs nothing
  ## real — a 64-bit address space holds far less, a 32-bit one no single
  ## 2 GiB block.

include "system/seqimpl"
include "system/stringimpl"
include "system/openarrays"

# The memory management strategy, chosen by `--mm:NAME`: `$MM` expands to
# `system/<name>`, so a strategy is a file and needs no `when` chain here.
# After `seqimpl`/`stringimpl`: `derefs` refers to some of their procs by
# declaration number. `seq`'s `when declared(nimSeqFenceEnter)` still sees a
# fence the runtime declares: generic bodies are checked when instantiated.
include "$MM"

include "system/refops"

func newConstr[T](t: typedesc[T]): T {.magic: "NewRef", nodecl.}
func new*[T: ref](x: out T) {.inline.} = x = newConstr(T)

template runnableExamples*(body: untyped) {.untyped.} =
  discard "ignore runnable examples"

func overflowFlag*(): bool {.magic: "OverflowFlag".}

template ord*[T: Ordinal|enum](x: T): int =
  ## Returns the internal `int` value of `x`, including for enum with holes
  ## and distinct ordinal types.
  int(x)

include "system/panics"
include "system/ownedrefs"

include "system/dyncalls"

func `of`*[T, S](x: T; y: typedesc[S]): bool {.magic: "Of", noSideEffect.}
  ## True if `x`'s runtime type is `S` or a subtype (runtime subtype check).
func procCall*[T](x: T): untyped {.magic: "ProcCall".}

type
  Rtti* = object
    dl: int
    dy: ptr UncheckedArray[uint32]
    mt: UncheckedArray[pointer]

func getRtti(dummy: pointer): ptr Rtti {.nodecl, noinit.} = discard "patched by vtables.nim"

type
  ComparableAndNegatable = concept
    func `<`(x, y: Self): bool
    func `-`(x: Self): Self

func abs*[T: ComparableAndNegatable](x: T): T {.inline.} =
  ## Returns the absolute value of `x`. Signed arithmetic wraps, so
  ## `abs(low(T)) == low(T)`: the result is not `>= 0` for every `x`, and
  ## `abs` states no `ensures`.
  result = if x < 0: -x else: x

func abs*(x: float64): float64 {.inline.} =
  ## Clears the sign bit, as C's fabs: abs(-0.0) is +0.0 (the generic `x < 0` test keeps -0.0).
  cast[float64](cast[uint64](x) and 0x7fff_ffff_ffff_ffff'u64)

func abs*(x: float32): float32 {.inline.} =
  ## Clears the sign bit, as C's fabsf.
  cast[float32](cast[uint32](x) and 0x7fff_ffff'u32)

template isNil*(s: cstring): bool = s == nil

func chr*(u: range[0..255]): char {.inline.} =
  ## Converts `u` to a `char`, same as `char(u)`.
  char(u.int)

include "system/formatfloat"

include "errorcodes/errorcodes"

var localErr* {.threadvar.}: ErrorCode

type
  ContinuationProc* = proc (coro: ptr CoroutineBase): Continuation {.nimcall.}
  Continuation* = object
    fn*: ContinuationProc
    env*: ptr CoroutineBase
  CoroutineBase* = object of RootObj
    caller*: Continuation
    callee*: ptr CoroutineBase

method cancel*(coro: ptr CoroutineBase) =
  discard "to override"

func delay*(): Continuation {.magic: "Delay".}
  ## Creates a continuation for the current coroutine's own continuation from the point
  ## of the call to `suspend` forward. Think of it as a reification of the "semicolon": To split up `a; b` use
  ## `a; let cont = delay(); suspend(); b`.

func delay*(x: typed): Continuation {.magic: "Delay".}
  ## Delays the execution of a `.passive` proc and returns a continuation representation
  ## this call. Think of it as a `toTask` builtin.

proc suspend*() {.magic: "Suspend".}
  ## Parks the current coroutine. In CPS, this inserts
  ## `return Continuation(fn: nil, env: this)`.

proc trivialTick(c: Continuation): Continuation =
  result = c.fn(c.env)




type
  Scheduler* = proc (c: Continuation): Continuation {.nimcall.}
    ## A scheduler is a function that takes a continuation and returns a new continuation.

var scheduler: Scheduler = trivialTick
proc setScheduler*(handler: Scheduler) {.inline.} =
  # XXX needs atomic store here
  scheduler = handler

proc advance*(c: Continuation): Continuation =
  ## Single steps through a list of continuations. Usually this does not need
  ## to be called directly. Used by the compiler to run a coroutine.
  result = scheduler(c)

type
  Join = object of CoroutineBase
    ## The side that waits for a coroutine: a regular proc's `complete`, or a
    ## `for` loop over a `.passive` iterator. It is the coroutine's `caller`,
    ## so the coroutine runs it when it finishes — on whichever thread resumed
    ## it — and at every `yield`, which also leaves its resume point in
    ## `resume`. Running it marks it `done` and continues at its own `caller`:
    ## nothing for a regular proc, the loop's next state in a `.passive` one.
    done: int
      ## 0 while the coroutine runs, 1 once it ran `j`. -1 while it runs
      ## cancelled: `=destroy` runs an abandoned iterator to its end, and every
      ## `yield` of a `.passive` iterator is followed by an `iterCancelled`
      ## check that returns, so the iterator's own exit path destroys its locals.
    resume: Continuation

proc joined(coro: ptr CoroutineBase): Continuation {.nimcall.} =
  let j = cast[ptr Join](coro)
  result = j.caller # before `done`: after it the waiter may reuse `j`
  atomicStoreN(addr j.done, 1, ATOMIC_RELEASE)

proc attach(j: ptr Join; c: Continuation) =
  ## Used by the compiler: `c`, fresh from `delay(call)` or an iterator's init,
  ## reports to `j` from now on.
  # field by field: a whole-object store would `=destroy` the old value first
  j.caller = Continuation(fn: nil, env: nil)
  j.done = 0
  j.resume = c
  if c.env != nil:
    c.env.caller = Continuation(fn: joined, env: cast[ptr CoroutineBase](j))

var passiveWaitHook: proc () {.nimcall.} = nil

proc setPassiveWaitHook*(hook: proc () {.nimcall.}) {.inline.} =
  ## What a thread does while it waits for a parked coroutine to finish: a
  ## thread pool makes it help with the pool's work, so a worker waiting here
  ## cannot starve the pool of the very worker that would resume it.
  passiveWaitHook = hook

func builtinCpuRelax() {.intrinsic: "CpuRelax".}

proc run(j: ptr Join) =
  ## Runs `j.resume` until the coroutine has run `j`: trampoline on this
  ## thread, and if it parked, wait for whoever resumes it.
  var c = j.resume
  j.resume = Continuation(fn: nil, env: nil)
  if j.done != -1: j.done = 0 # a cancelled run stays cancelled
  while not stopping(c):
    c = scheduler(c)
  while atomicLoadN(addr j.done, ATOMIC_ACQUIRE) <= 0:
    if passiveWaitHook != nil: passiveWaitHook()
    else: builtinCpuRelax()

proc complete*(c: Continuation) =
  ## Runs `c`, fresh from `delay(call)`, to completion — parks included, like a
  ## regular proc's call of a `.passive` proc, which is what the compiler turns
  ## such a call into.
  if not stopping(c):
    if c.env.caller.fn != nil:
      panic "complete: the coroutine already has a caller"
    var j = Join()
    attach(addr j, c)
    run(addr j)

proc iterYield(caller, resume: Continuation): Continuation =
  ## Used by the compiler: a `.passive` iterator's `yield` — record where it
  ## continues, then hand control to the loop.
  cast[ptr Join](caller.env).resume = resume
  result = caller

proc iterNext(j: ptr Join): bool =
  ## Used by the compiler: one step of a `for` loop in a regular proc, parks
  ## included. Answers whether the iterator yielded.
  run(j)
  result = j.resume.fn != nil

func iterAdvance(j: ptr Join) {.passive.} =
  ## Used by the compiler: one step of a `for` loop in a `.passive` routine. A
  ## suspension point the CPS transform lowers itself (`iterSwitch`), so this
  ## body never runs.
  discard

proc iterSwitch(j: ptr Join; next: Continuation): Continuation =
  ## Used by the compiler: what `iterAdvance` lowers to — the loop continues at
  ## `next` once the step is over, and the step starts now.
  j.caller = next
  result = j.resume
  j.resume = Continuation(fn: nil, env: nil)

func iterFinished(j: ptr Join): bool {.inline.} =
  ## Used by the compiler: did the step just taken end the iterator?
  result = j.resume.fn == nil

proc iterStop(coro: ptr CoroutineBase): Continuation {.nimcall.} =
  ## Not a state: a `.closure` iterator that is resumed only to return has this
  ## in its resume slot (`closeIter`).
  result = Continuation(fn: nil, env: nil)

func iterCancelled(coro: ptr CoroutineBase): bool {.inline.} =
  ## Used by the compiler: right after an iterator's `yield`, is the iterator
  ## resumed only to return? The `caller` of a `.passive` one is its loop's
  ## `Join` (`attach`).
  if coro.caller.fn == ContinuationProc(joined):
    result = cast[ptr Join](coro.caller.env).done == -1
  else:
    result = coro.caller.fn == ContinuationProc(iterStop)

proc `=destroy`(j: Join) =
  ## A `for` loop left before its iterator finished, by whatever way out of
  ## the loop's scope. The iterator is parked at a `yield`: resume it with
  ## `done = -1`, and it returns from there, destroying its locals and
  ## freeing its frame like any other return.
  if j.resume.env != nil:
    # the frame's `caller` is `j` itself, addressable unlike the parameter
    let jp = cast[ptr Join](j.resume.env.caller.env)
    jp.caller = Continuation(fn: nil, env: nil) # not the loop's next state
    while jp.resume.env != nil: # a `yield` on the way out parks it again
      jp.done = -1 # `joined` set it to 1 at that `yield`
      run(jp)

func `=wasMoved`(j: var Join) {.nodestroy, inline.} =
  ## No parked iterator to finish: `=destroy` has nothing to resume.
  j.resume = Continuation(fn: nil, env: nil)

proc `=copy`(dest: var Join; src: Join) {.error.}

func parked*(c: Continuation): bool {.inline.} =
  ## True when a coroutine has parked via `suspend()` and not yet been
  ## resumed. The `env` field identifies the coroutine frame.
  c.fn == nil and c.env != nil

func stopping*(c: Continuation): bool {.inline.} =
  ## True when a coroutine has no next step: either finished or parked.
  c.fn == nil

func finished*(c: Continuation): bool {.inline.} =
  ## True once a coroutine has run to completion. Compatible with
  ## Nim's `finished` builtin: returns `true` when there are no more values
  ## to produce. Used by the closure-iterator trampoline that the compiler
  ## emits for `for x in closureIter(...)` loops.
  ##
  ## Parked continuations (`suspend`) are not finished: they have
  ## `fn == nil` but a non-nil `env`.
  c.fn == nil and c.env == nil

proc closeIter(coro: ptr CoroutineBase) =
  ## Ends a `.closure` iterator: run with `iterStop` in its resume slot, it
  ## returns from its `yield`, or from its start, destroying its locals like
  ## any other return. As in `=destroy(Join)`, an error on the way out has no
  ## one to go to, and a `yield` on the way out parks the iterator again.
  var c = Continuation(fn: nil, env: coro)
  while c.env != nil:
    let next = coro.caller.fn
    coro.caller.fn = iterStop
    c = next(coro)

type
  IterState = object of RootObj
    ## What the copies of a `.closure` iterator value share. It is to them what
    ## the `Join` is to a `for` loop: the `caller` of the iterator's frame, and
    ## its `=destroy` closes an iterator that is still parked.
    ## Every loop over the value may still hold the frame when one of them ends
    ## the iterator, so its memory lives as long as this object.
    frame: ptr CoroutineBase ## nil before the first call
    finished: bool
    dropped: bool ## closed by `=destroy`, not by a loop
    loopOwned: bool ## made for a single `for` loop, which closes it
    restarted: bool ## a loop resumed the frame with new arguments
    captured: ref RootObj ## the environment of a capturing iterator

func `=wasMoved`(s: var IterState) {.nodestroy, inline.} =
  s.frame = nil
  `=wasMoved`(s.captured)

proc `=destroy`(s: IterState) =
  if s.frame != nil:
    if not s.finished:
      # the frame's `caller` is `s` itself, addressable unlike the parameter
      cast[ptr IterState](s.frame.caller.env).dropped = true
      closeIter(s.frame)
    deallocFrame(s.frame)
  `=destroy`(s.captured)

proc `=copy`(dest: var IterState; src: IterState) {.error.}

func newIterState(captured: ref RootObj; loopOwned: bool): ref RootObj =
  ## Used by the compiler: the second half of a `.closure` iterator value.
  result = (ref IterState)(captured: captured, loopOwned: loopOwned)

func iterState(caller: Continuation): ptr IterState {.inline.} =
  ## nil for an iterator that a loop calls directly.
  cast[ptr IterState](caller.env)

func iterFrame(caller: Continuation): ptr CoroutineBase =
  ## Used by the compiler: the frame a call of a `.closure` iterator resumes,
  ## nil when it starts a new one.
  let s = iterState(caller)
  result = if s != nil and not s.finished: s.frame else: nil

proc iterStarted(c: Continuation): Continuation =
  ## Used by the compiler: the first step of a new `.closure` iterator frame.
  ## The call of an iterator value that has finished runs no loop, but only the
  ## body destroys the arguments and frees the frame: it is closed instead.
  let s = iterState(c.env.caller)
  c.env.caller.fn = c.fn
  result = c
  if s != nil:
    if s.finished:
      closeIter(c.env)
      result = Continuation(fn: nil, env: nil)
    else:
      s.frame = c.env

proc iterResumed(coro: ptr CoroutineBase): Continuation =
  ## Used by the compiler: the next step of an iterator value's frame, which
  ## has been handed the arguments of a new call.
  iterState(coro.caller).restarted = true
  result = Continuation(fn: coro.caller.fn, env: coro)

proc iterStep(c: Continuation): Continuation =
  ## Used by the compiler: one step of a `for` loop over a `.closure` iterator.
  ## It starts where the iterator is parked, which `c` does not know when
  ## another loop over the same value has moved it on.
  if c.env == nil: return c # the value has finished, see `iterStarted`
  let next = c.env.caller.fn
  result = scheduler(Continuation(fn: if next != nil: next else: c.fn, env: c.env))

func iterDropped(coro: ptr CoroutineBase): bool =
  ## Used by the compiler: after a `yield`, does the iterator end because its
  ## value went away? Then no loop is left whose variable it could yield into.
  let s = iterState(coro.caller)
  result = s != nil and s.dropped

proc iterRestarted(coro: ptr CoroutineBase): bool =
  ## Used by the compiler: after a `yield`, are there new arguments to take?
  let s = iterState(coro.caller)
  result = s != nil and s.restarted
  if result: s.restarted = false

func iterCaptured(coro: ptr CoroutineBase): ptr (ref RootObj) =
  ## Used by the compiler: a capturing iterator's environment.
  result = addr iterState(coro.caller).captured

proc iterDone(coro: ptr CoroutineBase): Continuation =
  ## Used by the compiler: the last step of a `.closure` iterator.
  let s = iterState(coro.caller)
  if s != nil and s.frame == coro:
    s.finished = true
    coro.caller.fn = iterStop # for the other loops that hold the frame
  else:
    deallocFrame(coro)
  result = Continuation(fn: nil, env: nil)

proc finalizeCoroutine*(c: var Continuation) =
  ## The end of a `for` loop over a `.closure` iterator, however it was left.
  ## An iterator that is still parked is closed, unless it belongs to an iterator
  ## value: the next loop over the value resumes it.
  if c.env != nil:
    cancel(c.env)
    let s = iterState(c.env.caller)
    if s == nil or s.loopOwned: closeIter(c.env)
    c.fn = nil
    c.env = nil

type
  IterLoop = object
    ## A `for` loop over a `.closure` iterator: a local of the loop's scope, so
    ## that its `=destroy` ends the loop on every way out, like `Join`'s.
    it: ptr Continuation

func `=wasMoved`(l: var IterLoop) {.nodestroy, inline.} = l.it = nil

proc `=destroy`(l: IterLoop) =
  if l.it != nil: finalizeCoroutine(l.it[])

proc `=copy`(dest: var IterLoop; src: IterLoop) {.error.}

func iterLoop(c: var Continuation): IterLoop {.inline.} =
  ## Used by the compiler: `c` is the loop's continuation.
  result = IterLoop(it: addr c)

func `==`*[T: tuple|object](x, y: T): bool =
  ## Return true only if each fields of `x` and `y` are equal.
  for xf, yf in fields(x, y):
    if xf != yf: return false
  return true

func `==`*[T: Equatable](x, y: seq[T]): bool =
  ## Generic equals operator for sequences: relies on a equals operator for
  ## the element type `T`.
  if x.len != y.len:
    return false

  if y.rawData == x.rawData:
    return true

  for i in 0 ..< x.len:
    if x[i] != y[i]:
      return false

  return true

const HexChars = "0123456789ABCDEF"

func addEscapedChar*(s: var string, c: char) {.noSideEffect, inline.} =
  ## Adds a char to string `s` and applies the following escaping:
  ##
  ## * replaces any ``\`` by `\\`
  ## * replaces any `'` by `\'`
  ## * replaces any `"` by `\"`
  ## * replaces any `\a` by `\\a`
  ## * replaces any `\b` by `\\b`
  ## * replaces any `\t` by `\\t`
  ## * replaces any `\n` by `\\n`
  ## * replaces any `\v` by `\\v`
  ## * replaces any `\f` by `\\f`
  ## * replaces any `\r` by `\\r`
  ## * replaces any `\e` by `\\e`
  ## * replaces any other character not in the set `{\21..\126}`
  ##   by `\xHH` where `HH` is its hexadecimal value
  ##
  ## The procedure has been designed so that its output is usable for many
  ## different common syntaxes.
  ##
  ## .. warning:: This is **not correct** for producing ANSI C code!
  ##
  case c
  of '\a': s.add "\\a" # \x07
  of '\b': s.add "\\b" # \x08
  of '\t': s.add "\\t" # \x09
  of '\n': s.add "\\n" # \x0A
  of '\v': s.add "\\v" # \x0B
  of '\f': s.add "\\f" # \x0C
  of '\r': (when defined(nimLegacyAddEscapedCharx0D): s.add "\\c" else: s.add "\\r") # \x0D
  of '\e': s.add "\\e" # \x1B
  of '\\': s.add("\\\\")
  of '\'': s.add("\\'")
  of '\"': s.add("\\\"")
  of {'\32'..'\126'} - {'\\', '\'', '\"'}: s.add(c)
  else:
    s.add("\\x")
    let n = ord(c)
    s.add(HexChars[int((n and 0xF0) shr 4)])
    s.add(HexChars[int(n and 0xF)])

func addQuoted*[T](s: var string, x: T) {.untyped.} =
  ## Appends `x` to string `s` in place, applying quoting and escaping
  ## if `x` is a string or char.
  ##
  ## See `addEscapedChar <#addEscapedChar,string,char>`_
  ## for the escaping scheme. When `x` is a string, characters in the
  ## range `{\128..\255}` are never escaped so that multibyte UTF-8
  ## characters are untouched (note that this behavior is different from
  ## `addEscapedChar`).
  ##
  ## The Nim standard library uses this function on the elements of
  ## collections when producing a string representation of a collection.
  ## It is recommended to use this function as well for user-side collections.
  ## Users may overload `addQuoted` for custom (string-like) types if
  ## they want to implement a customized element representation.
  ##
  ##   ```nim
  ##   var tmp = ""
  ##   tmp.addQuoted(1)
  ##   tmp.add(", ")
  ##   tmp.addQuoted("string")
  ##   tmp.add(", ")
  ##   tmp.addQuoted('c')
  ##   assert(tmp == """1, "string", 'c'""")
  ##   ```
  when T is string or T is cstring:
    s.add("\"")
    for c in x:
      # Only ASCII chars are escaped to avoid butchering
      # multibyte UTF-8 characters.
      if c <= 127.char:
        s.addEscapedChar(c)
      else:
        s.add c
    s.add("\"")
  elif T is char:
    s.add("'")
    s.addEscapedChar(x)
    s.add("'")
  # prevent temporary string allocation
  elif T is SomeInteger:
    s.addInt(x)
  elif T is SomeFloat:
    s.addFloat(x)
  elif compiles(s.add(x)):
    s.add(x)
  else:
    s.add($x)

type
  Natural* = range[0 .. high(int)]
    ## is an `int` type ranging from zero to the maximum value
    ## of an `int`.
    ##
    ## It is a real `range` type, so a `Natural` parameter *states* `0 <= x` and
    ## the contract analysis reads it straight off the type
    ## (`contracts_fir.seedRangeFacts`). That is what lets an indexing routine
    ## discharge the lower half of `0 <= i and i < s.len` without a guard or a
    ## `.requires` at any call site. Binding a value to a `Natural` owes
    ## `0 <= value` in return, and that obligation is proven at compile time —
    ## no range check is ever emitted.

  Positive* = range[1 .. high(int)]
    ## is an `int` type ranging from one to the maximum value
    ## of an `int`. Like `Natural`, it is a real `range` type.

  HSlice*[T, U] = object   ## "Heterogeneous" slice type.
    a*: T                  ## The lower bound (inclusive).
    b*: U                  ## The upper bound (inclusive).
  Slice*[T] = HSlice[T, T] ## An alias for `HSlice[T, T]`.

func `..`*[T, U](a: sink T; b: sink U): HSlice[T, U] {.inline.} =
  ## Binary `slice`:idx: operator that constructs an interval `[a, b]`, both `a`
  ## and `b` are inclusive.
  ##
  ## Slices can also be used in the set constructor and in ordinal case
  ## statements, but then they are special-cased by the compiler.
  ##   ```nim
  ##   let a = [10, 20, 30, 40, 50]
  ##   echo a[2 .. 3] # @[30, 40]
  ##   ```
  result = HSlice[T, U](a: a, b: b)

func `..<`*[T, U: Ordinal](a: sink T; b: sink U): HSlice[T, U] {.inline.} =
  ## Binary `..<` operator that constructs the half-open interval `[a, b)`,
  ## i.e. it is equivalent to `a .. pred(b)`.
  ##
  ## This is the *value* form used by slice indexing such as `s[a ..< b]`;
  ## the for-loop form `for i in a ..< b` resolves to the `..<` iterator.
  result = HSlice[T, U](a: a, b: pred(b))

func contains*[T: Comparable](s: Slice[T]; x: T): bool {.inline.} =
  ## True when `x` lies within the inclusive interval `s`; enables `x in a .. b`.
  not (x < s.a) and not (s.b < x)

type
  BackwardsIndex* = distinct int ## Type constructed by `^` for reversed
                                 ## array/string/seq access.

template `^`*(x: int): BackwardsIndex = BackwardsIndex(x)
  ## Builtin `roof`:idx: operator. `a[^x]` is a shortcut for `a[a.len - x]`.

func `[]`*[T](s: seq[T]; i: BackwardsIndex): var T {.requires: (int(i) <= s.len and int(i) >= 1), inline.} =
  let k = s.len - int(i)
  {.assume: k >= 0 and k < s.len.}
  result = s[k]

func `[]`*[T](s: openArray[T]; i: BackwardsIndex): lent T {.requires: (int(i) <= s.len and int(i) >= 1), inline.} =
  let k = s.len - int(i)
  {.assume: k >= 0 and k < s.len.}
  result = s[k]

func `[]`*(s: string; i: BackwardsIndex): char {.requires: (int(i) <= s.len and int(i) >= 1), alwaysInline.} =
  let k = s.len - int(i)
  {.assume: k >= 0 and k < s.len.}
  result = s[k]

func `[]=`*[T](s: var openArray[T]; i: BackwardsIndex; x: sink T) {.requires: (int(i) <= s.len and int(i) >= 1), inline.} =
  let k = s.len - int(i)
  {.assume: k >= 0 and k < s.len.}
  s[k] = x

func `[]=`*(s: var string; i: BackwardsIndex; x: char) {.requires: (int(i) <= s.len and int(i) >= 1),
    ensures: s.len == old(s.len), inline.} =
  let k = s.len - int(i)
  {.assume: k >= 0 and k < s.len.}
  s[k] = x

template `..^`*(a, b: untyped): untyped =
  ## A shortcut for `a .. ^b`. Note that `a .. ^b` would be tokenized as
  ## `a` `..^` `b` anyway, so this operator must exist for that to parse.
  a .. ^b

# ---- slice indexing ----
# These live here (rather than in `system/stringimpl` or `system/seqimpl`)
# because they read `HSlice`'s `a`/`b` fields, and `HSlice` is declared above
# in this file *after* those includes. A field read placed textually before
# the type's declaration binds to the wrong same-named field.

func `[]`*(s: string; x: HSlice[int, int]): string {.inline.} =
  ## Slice indexing: returns the substring for the inclusive range `x.a .. x.b`
  ## (a fresh copy). Works with `s[a .. b]` and `s[a ..< b]`.
  result = substr(s, x.a, x.b)

func `[]`*(s: string; x: HSlice[int, BackwardsIndex]): string {.inline.} =
  ## Slice indexing with a backwards upper bound, e.g. `s[a .. ^1]`.
  result = substr(s, x.a, s.len - int(x.b))

func `[]`*[T](s: seq[T]; x: HSlice[int, int]): seq[T] {.nodestroy.} =
  ## Slice indexing: returns a fresh `seq` with copies of the elements in the
  ## inclusive range `x.a .. x.b`. Works with `s[a .. b]` and `s[a ..< b]`.
  let a = max(x.a, 0)
  let b = min(x.b, s.len - 1)
  let n = if b >= a: (b - a) + 1 else: 0
  {.assume: n >= 0.} # `0 <= a <= b < s.len`, or 0
  result = newSeqUninit[T](n)
  # `result.len`, not `n`: it is 0 when the allocation was refused.
  var i = 0
  while i < result.len:
    {.cast(noSideEffect).}:
      (result.rawData[i]) = `=dup`(s.rawData[a+i])
    inc i

func `[]`*[T](s: seq[T]; x: HSlice[int, BackwardsIndex]): seq[T] {.inline.} =
  ## Slice indexing with a backwards upper bound, e.g. `s[a .. ^1]`.
  result = s[x.a .. (s.len - int(x.b))]

func splice(s: var string; first, last: int; b: string) =
  # Like the slice `[]`, an out-of-range bound is clamped: `a .. e - 1` is the replaced range.
  let a = min(max(first, 0), s.len)
  let e = max(min(last + 1, s.len), a)
  var r = substr(s, 0, a - 1)
  r.add b
  r.add substr(s, e, s.len - 1)
  s = r

func `[]=`*(s: var string; x: HSlice[int, int]; b: string) {.inline.} =
  ## Slice assignment: replaces the inclusive range `x.a .. x.b` by `b`; when
  ## `b.len` differs from the range's length the string grows or shrinks.
  splice(s, x.a, x.b, b)

func `[]=`*(s: var string; x: HSlice[int, BackwardsIndex]; b: string) {.inline.} =
  ## Slice assignment with a backwards upper bound, e.g. `s[a .. ^2] = b`.
  splice(s, x.a, s.len - int(x.b), b)

func splice[T](s: var seq[T]; first, last: int; b: openArray[T]) =
  let a = min(max(first, 0), s.len)
  let e = max(min(last + 1, s.len), a)
  var r = s[0 ..< a]
  var i = 0
  while i < b.len:
    r.add b[i]
    inc i
  # `e >= a >= 0` by the clamps above
  {.assume: 0 <= e.}
  i = e
  while i < s.len:
    r.add s[i]
    inc i
  s = r

func `[]=`*[T](s: var seq[T]; x: HSlice[int, int]; b: openArray[T]) {.inline.} =
  ## Slice assignment: replaces the elements of the inclusive range
  ## `x.a .. x.b` by `b`; when `b.len` differs from the range's length the
  ## sequence grows or shrinks.
  splice(s, x.a, x.b, b)

func `[]=`*[T](s: var seq[T]; x: HSlice[int, BackwardsIndex]; b: openArray[T]) {.inline.} =
  ## Slice assignment with a backwards upper bound, e.g. `s[a .. ^2] = b`.
  splice(s, x.a, s.len - int(x.b), b)

type
  TypeOfMode* = enum ## Possible modes of `typeof`.
    typeOfProc,      ## Prefer the interpretation that means `x` is a proc call.
    typeOfIter       ## Prefer the interpretation that means `x` is an iterator call.

func typeof*(x: untyped; mode = typeOfIter): typedesc {.magic: TypeOf.}
  ## Builtin `typeof` operation for accessing the type of an expression.

func allocFrame*(size: int): ptr CoroutineBase =
  ## Allocates a new coroutine frame of the given size on the heap.
  ##
  ## ZEROED, and that is load-bearing rather than tidy. A frame holds the
  ## coroutine's locals, and the CPS lowering writes them with ordinary
  ## DESTRUCTIVE assignments — `=destroy` the old value, then store the new one —
  ## including the very first write, when there is no old value. On raw `alloc`
  ## memory that first `=destroy` reads whatever the allocator last left there:
  ## for a `string` it is `nimStrDestroy` branching on a garbage `slen`, and a
  ## garbage `slen > 14` would call `dealloc` on a garbage pointer.
  ##
  ## Zero is a valid — and destructible — initial value for every type that can
  ## live in a frame: a `string` reads `slen = 0` (the empty short string), a
  ## `seq` reads `data = nil`, a `ref` reads nil, and `=destroy` on each is a
  ## no-op. `deallocFrame` below also reads `frame.callee` before anything is
  ## guaranteed to have written it.
  ##
  ## The alternative — teaching the lowering to emit an initializing store for the
  ## first write to each frame field — is better code, and is not a prerequisite
  ## for this being correct: it would make the memset redundant, not necessary.
  result = cast[ptr CoroutineBase](alloc0(size))

func deallocFrame*(frame: ptr CoroutineBase) =
  ## Frees a coroutine frame previously allocated by `allocFrame`.
  if frame.callee != nil:
    dealloc(frame)

type
  Exception* = object of RootObj
    msg*: string

var exc* {.threadvar.}: ref Exception

proc newException*[T](exceptn: typedesc[T]; message: string): ref T {.inline, untyped.} =
  ## Creates a heap-based exception object of type `T` for Nim 2 interop:
  ## `raise newException(ValueError, "wrong value")`.
  new(result)
  result.msg = message

func instantiationInfo*(): tuple[filename: string, line: int, column: int] {.magic: "InstantiationInfo".}
  ## The source position of the call. Inside a template body it is the
  ## position of the template's call site, so a template can report where it
  ## was invoked. `filename` is the file name without directories.

template uncheckedBorrow*(x: untyped): untyped =
  ## `x`, borrowed without the borrow checker's protection: the programmer
  ## vouches that nothing mutates `x` while the borrow lasts. Needed to
  ## iterate a location reached through a `ref`, which an alias of the `ref`
  ## could otherwise mutate under the loop:
  ##
  ##   ```nim
  ##   for k, v in uncheckedBorrow(node.table):
  ##     echo k
  ##   ```
  ##
  ## A `seq` is better iterated by index, and any container can be moved out
  ## of its location for the loop and back in afterwards; neither needs such
  ## a promise.
  addr(x)[]

include "system/dollars"
