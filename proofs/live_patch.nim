## The model of the live reload, for tlanif: how nifexec replaces the code of a running
## program (Linux x86-64). It stops every thread, writes, moves the globals, turns
## entries into jumps and resumes. README.md, section 5, says which action stands for
## which code.
##
## Two halves that meet only in "a thread runs": the ptrace protocol (births,
## signals, reports, SIGSTOPs) and what the threads execute (an ordinary proc that
## updates a global, a passive proc that suspends).
##
## What nifexec decides about a thread is not written here: tracedthreads.nim has it,
## and `table` runs that code on every input. A guard of it is switched off by changing
## what goes in or comes out.
##
## Prints the model:
##   live_patch [guard to switch off, or none [threads patches refusals signals calls [loops [asks]]]]
import std/[os, strutils]
import ../src/nifexec/tracedthreads

type
  Guard = enum
    gNone = "none"
    gNewborn = "newborn"        ## a thread born during the stop is not kept stopped
    gKnownOnly = "knownOnly"    ## the stop waits only for the threads the runner knows
    gGiveBack = "giveBack"      ## a thread goes on without the signal that had stopped it
    gKeepsHeld = "keepsHeld"    ## that signal is not forgotten when the thread goes on
    gStateJumps = "stateJumps"  ## the states of a passive proc get jumps too
    gNoJump = "noJump"          ## the ordinary proc gets no jump
    gNoObstacle = "noObstacle"  ## a proc in progress does not stop the move of a global
    gRefuseLate = "refuseLate"  ## the refusal comes after the first jump was written
    gSendAgain = "sendAgain"    ## a SIGSTOP is sent although one is still on its way
    gNoWait = "noWait"          ## the stop does not wait for the threads at all
    gLoopUnseen = "loopUnseen"  ## the move does not look where a loop goes on
    gNoPassiveJump = "noPassiveJump" ## the entry of a passive proc gets no jump
    gNoRelease = "noRelease"    ## the threads in `maybeHotCodeReload` are not told to go on
    gPlainAnswer = "plainAnswer" ## a thread answers without a look at what it answers to

  Sizes = object
    threads, patches, refusals, signals, calls: int
    loops: int                  ## 1: the proc is a loop, and versions that do not use the global
    asks: int                   ## 1: the program calls `maybeHotCodeReload`, nifexec waits for it

  Expr = distinct string        ## NIF text
  Var = object
    name: string
    sets: seq[string]           ## what it is indexed by
    domain, init: Expr          ## the initial value may use x, the first index
  Update = object
    name: string
    value: Expr

const
  Stop = 0           # SIGSTOP; the signals of the program are 1..signals
  LogLen = 4
  OsStates = ["unborn", "run", "trap", "dead"]
  RpcStates = ["idle", "kill", "drain", "decide", "jump", "resume"]
  # a reload of a program that calls `maybeHotCodeReload`: from `awaitCall` to `release`
  PhaseStates = ["none", "asked", "answered", "gaveUp", "over"]
  CallStates = ["out", "seen", "waits"]   # where a thread is in `maybeHotCodeReload`
  Wanted = 1         # the values of `nimReloadState`; 0: no reload
  Answered = 2

# ---- NIF: a global symbol ends in a dot, a bound one does not ----

func `$`(e: Expr): string {.borrow.}
func node(tag: string; kids: varargs[Expr]): Expr =
  var text = "(" & tag
  for kid in kids: text.add " " & $kid
  Expr(text & ")")

func v(name: string): Expr = Expr(name & ".0.")
func p(name: string): Expr = Expr(name & ".0")
func binder(name: string): Expr = Expr(":" & name & ".0")
func lit(state: string): Expr = v("s_" & state)
func num(n: int): Expr = Expr($n)
func tru(): Expr = Expr("(true)")
func fls(): Expr = Expr("(false)")

func eq(a, b: Expr): Expr = node("eq", a, b)
func neq(a, b: Expr): Expr = node("neq", a, b)
func lt(a, b: Expr): Expr = node("lt", a, b)
func le(a, b: Expr): Expr = node("le", a, b)
func gt(a, b: Expr): Expr = node("gt", a, b)
func plus(a, b: Expr): Expr = node("plus", a, b)
func minus(a, b: Expr): Expr = node("minus", a, b)
func neg(a: Expr): Expr = node("not", a)
func implies(a, b: Expr): Expr = node("implies", a, b)
func ifElse(cond, a, b: Expr): Expr = node("if", cond, a, b)
func all(xs: varargs[Expr]): Expr = node("and", xs)
func any(xs: varargs[Expr]): Expr = node("or", xs)
func forall(name, set: string; body: Expr): Expr = node("forall", binder(name), v(set), body)
func exists(name, set: string; body: Expr): Expr = node("exists", binder(name), v(set), body)
func at(name: string; i: Expr): Expr = node("apply", v(name), i)
func at(name: string; i, j: Expr): Expr = node("apply", at(name, i), j)
func among(lo, hi: int): Expr = node("range", num(lo), num(hi))
func among(states: openArray[string]): Expr =
  var xs: seq[Expr] = @[]
  for s in states: xs.add lit(s)
  node("set", xs)

func each(sets: seq[string]; body: Expr): Expr =
  # A function over the sets: its arguments are x and y.
  result = body
  for i in countdown(sets.high, 0):
    result = node("funof", binder(["x", "y"][i]), v(sets[i]), result)

func table(given: seq[Expr]; answer: proc (given: seq[bool]): Expr {.noSideEffect.}): Expr =
  # What `answer` says for all values of `given`, as nested conditions.
  func rest(known: seq[bool]): Expr =
    if known.len == given.len: return answer(known)
    let yes = rest(known & true)
    let no = rest(known & false)
    if $yes == $no: yes else: ifElse(given[known.len], yes, no)
  rest(@[])

# ---- the model ----

func livePatch(s: Sizes; off: Guard): string =
  let
    noReport = s.signals + 1
    birth = s.signals + 2
    clone = s.signals + 3
    t = p("t")
    u = p("u")
    w = p("w")
    sg = p("s")
    x = p("x")
    y = p("y")

  func isOff(g: Guard): Expr = (if g == off: tru() else: fls())
  func isOn(g: Guard): Expr = (if g == off: fls() else: tru())
  func rpc(name: string): Expr = eq(v("rpc"), lit(name))
  func phase(name: string): Expr = eq(v("phase"), lit(name))
  func callIs(t: Expr; name: string): Expr = eq(at("call", t), lit(name))
  func osIs(t: Expr; name: string): Expr = eq(at("os", t), lit(name))
  func live(t: Expr): Expr = any(osIs(t, "run"), osIs(t, "trap"))

  func follow(jumps: string; start: Expr): Expr =
    # An entry that has no jump leads to itself, so this ends at the newest version.
    result = start
    for i in 1 .. s.patches: result = at(jumps, result)

  # The steps of the passive proc: 1, 2, 3 in the even versions and 4, 1, 2, 3 in
  # the odd ones. States are numbered by position, so a step put in front shifts
  # all of them.
  func isOdd(version: Expr): Expr =
    var odd: seq[Expr] = @[]
    for g in countup(1, s.patches, 2): odd.add eq(version, num(g))
    if odd.len == 0: fls() else: any(odd)
  func stepCount(version: Expr): Expr = ifElse(isOdd(version), num(4), num(3))
  func step(version, i: Expr): Expr =
    ifElse(isOdd(version), ifElse(eq(i, num(1)), num(4), minus(i, num(1))), i)

  # ---- the variables ----
  let
    boolean = Expr("(bool)")
    versions = among(0, s.patches)
    counts = among(0, s.calls)
    # A round of the loop adds 1 to the global; a call has one round per version it
    # gets to by way of its loop.
    sums = among(0, s.calls * (s.patches + 1))
    isFirst = eq(x, num(1))
  func single(name: string; domain, init: Expr): Var =
    Var(name: name, sets: @[], domain: domain, init: init)
  func perThread(name: string; domain, init: Expr): Var =
    Var(name: name, sets: @["Threads"], domain: domain, init: init)
  func perVersion(name: string; init: Expr): Var =
    Var(name: name, sets: @["Versions"], domain: versions, init: init)
  func perSignal(name: string; domain: Expr): Var =
    Var(name: name, sets: @["Signals"], domain: domain, init: num(0))
  func perBoth(name, a, b: string; domain, init: Expr): Var =
    Var(name: name, sets: @[a, b], domain: domain, init: init)

  let vars = @[
    # the kernel
    perThread("os", among(OsStates), ifElse(isFirst, lit("run"), lit("unborn"))),
    perThread("report", among(0, clone), num(noReport)),     # what waitpid has to tell
    perBoth("pending", "Threads", "Signals", boolean, fls()),
    # the runner: the fields of Child
    single("rpc", among(RpcStates), lit("idle")),
    single("stopping", boolean, fls()),
    perThread("known", boolean, isFirst),
    perThread("stopped", boolean, fls()),
    perBoth("held", "Threads", "Signals", boolean, fls()),
    perThread("due", boolean, fls()),                        # our SIGSTOP is on its way
    perThread("toDo", boolean, fls()),                       # to stop; then: was stopped
    # the program
    single("gen", versions, num(0)),
    single("tries", among(0, s.refusals), num(0)),
    single("phase", among(PhaseStates), lit("none")),
    single("ask", among(0, Answered), num(0)),               # `nimReloadState`
    perThread("call", among(CallStates), lit("out")),
    perVersion("jumpF", x), perVersion("jumpP", x), perVersion("jumpS", x),
    perVersion("loc", num(0)),
    perVersion("jumpL", x),                                  # the loop of the proc
    Var(name: "uses", sets: @["Versions"], domain: boolean, init: (if s.loops == 0: tru() else: fls())),
    perBoth("mem", "Versions", "Threads", sums, num(0)),
    # the code and the globals from when the program was stopped
    single("genWas", versions, num(0)),
    perVersion("jumpFWas", num(0)), perVersion("jumpPWas", num(0)),
    perVersion("jumpSWas", num(0)), perVersion("locWas", num(0)),
    perBoth("memWas", "Versions", "Threads", sums, num(0)),
    # what the threads do
    perThread("inF", boolean, fls()),
    perThread("ver", versions, num(0)),
    perThread("entered", versions, num(0)),
    perThread("began", versions, num(0)),
    perThread("reg", sums, num(0)),
    perThread("calls", counts, num(0)),
    perThread("adds", sums, num(0)),
    single("started", boolean, fls()),                       # the one passive call
    single("since", versions, num(0)),
    single("first", versions, num(0)),
    single("now", versions, num(0)),
    single("done", among(0, LogLen), num(0)),
    Var(name: "log", sets: @["Steps"], domain: among(0, 4), init: num(0)),
    # the signals of the program
    perSignal("target", among(0, s.threads)),
    perSignal("delivered", among(0, 2))]
  const Copied = ["gen", "jumpF", "jumpP", "jumpS", "loc", "mem"]

  func setsOf(name: string): seq[string] =
    for sv in vars:
      if sv.name == name: return sv.sets
    raiseAssert "no variable " & name

  func set(name: string; value: Expr): Update =
    # An indexed variable gets this value everywhere; it may use x and y.
    Update(name: name, value: each(setsOf(name), value))
  func setAt(name: string; i, value: Expr): Update =
    Update(name: name, value: node("except", v(name), node("mapsto", i, value)))
  func setAt(name: string; i, j, value: Expr): Update =
    setAt(name, i, node("except", Expr("(at)"), node("mapsto", j, value)))

  var lines = @["(stmts"]
  func symbols(names: openArray[string]): string =
    for name in names: result.add " :" & $v(name)
  func def(name: string; body: Expr): string = "(def" & symbols([name]) & "\n  " & $body & ")"

  var states: seq[string] = @[]
  for state in @OsStates & @RpcStates & @PhaseStates & @CallStates: states.add "s_" & state
  var names: seq[string] = @[]
  var uses: seq[Expr] = @[]
  for sv in vars:
    names.add sv.name
    uses.add v(sv.name)
  lines.add "(constants" & symbols(["Threads", "Versions", "Signals", "Steps", "States"]) & ")"
  lines.add $node("assign", v("Threads"), among(1, s.threads))
  lines.add $node("assign", v("Versions"), versions)
  lines.add $node("assign", v("Signals"), among(0, s.signals))
  lines.add $node("assign", v("Steps"), among(1, LogLen))
  lines.add "(models " & $v("States") & symbols(states) & ")"
  lines.add "(variables" & symbols(names) & ")"

  var typeOk, init: seq[Expr] = @[]
  for sv in vars:
    var ok = case sv.sets.len
      of 0: node("in", v(sv.name), sv.domain)
      of 1: node("in", at(sv.name, x), sv.domain)
      else: node("in", at(sv.name, x, y), sv.domain)
    for i in countdown(sv.sets.high, 0): ok = forall(["x", "y"][i], sv.sets[i], ok)
    typeOk.add ok
    init.add node("prime", v(sv.name), each(sv.sets, sv.init))
  lines.add def("TypeOK", all(typeOk))
  lines.add def("Init", all(init))

  var actions: seq[Expr] = @[]
  proc action(name: string; params: openArray[string]; guard: Expr; updates: varargs[Update]) =
    # params: t and u are threads, s is a signal
    var parts = @[guard]
    var kept: seq[Expr] = @[]
    for up in updates: parts.add node("prime", v(up.name), up.value)
    for sv in vars:
      var changes = false
      for up in updates: changes = changes or up.name == sv.name
      if not changes: kept.add v(sv.name)
    parts.add node("unchanged", kept)
    var body = all(parts)
    for i in countdown(params.high, 0):
      body = exists(params[i], if params[i] == "s": "Signals" else: "Threads", body)
    lines.add def(name, body)
    actions.add v(name)

  # ---- the kernel and the threads of the program ----
  let gen = v("gen")
  let next = plus(gen, num(1))
  let isRunning = osIs(t, "run")
  let isFree = all(isRunning, callIs(t, "out"))   # it can do something else
  action("Spawn", ["t", "u"],                     # PTRACE_O_TRACECLONE: both stop
    all(isFree, osIs(u, "unborn"),
        forall("w", "Threads", implies(lt(w, u), neg(osIs(w, "unborn"))))),
    set("os", ifElse(any(eq(x, t), eq(x, u)), lit("trap"), at("os", x))),
    set("report", ifElse(eq(x, t), num(clone), ifElse(eq(x, u), num(birth), at("report", x)))))
  action("Exit", ["t"],
    all(neq(t, num(1)), isFree, neg(at("inF", t)), eq(at("calls", t), num(s.calls))),
    setAt("os", t, lit("dead")), setAt("due", t, fls()),
    set("pending", all(neq(x, t), at("pending", x, y))))
  action("Send", ["t", "s"],
    all(neq(sg, num(Stop)), eq(at("target", sg), num(0)), live(t)),
    setAt("target", sg, t), setAt("pending", t, sg, tru()))
  action("SeeSignal", ["t", "s"],                 # a signal-delivery-stop
    all(isRunning, at("pending", t, sg)),
    setAt("os", t, lit("trap")), setAt("report", t, sg), setAt("pending", t, sg, fls()))

  # F is a loop, one round in each version it gets to. A version that uses the global
  # reads it when the round starts and writes it when the round ends, at the place that
  # its code was built for (loc).
  let entry = follow("jumpF", num(0))             # callers have the first address
  func usesG(version: Expr): Expr = at("uses", version)
  action("EnterF", ["t"],
    all(isFree, neg(at("inF", t)), lt(at("calls", t), num(s.calls))),
    setAt("inF", t, tru()), setAt("ver", t, entry), setAt("entered", t, gen),
    setAt("began", t, entry),
    setAt("reg", t, ifElse(usesG(entry), at("mem", at("loc", entry), t), num(0))))
  let ver = at("ver", t)
  let wrote = all(usesG(ver), eq(x, at("loc", ver)), eq(y, t))   # where the round ends
  let afterRound = ifElse(wrote, plus(at("reg", t), num(1)), at("mem", x, y))
  let added = ifElse(usesG(ver), plus(at("adds", t), num(1)), at("adds", t))
  action("LeaveF", ["t"], all(isRunning, at("inF", t)),
    setAt("inF", t, fls()),
    set("mem", afterRound), setAt("adds", t, added),
    setAt("calls", t, plus(at("calls", t), num(1))))
  # At the head of its loop a thread goes on in the next version, and right there on
  # to the one after it if that has a jump at its head as well (enters in moves.nim).
  let onward = follow("jumpL", ver)
  func memAfter(place: Expr): Expr =              # of t, once the round has ended
    ifElse(all(usesG(ver), eq(place, at("loc", ver))), plus(at("reg", t), num(1)),
           at("mem", place, t))
  action("LoopF", ["t"], all(isRunning, at("inF", t), neq(at("jumpL", ver), ver)),
    set("mem", afterRound), setAt("adds", t, added), setAt("ver", t, onward),
    setAt("reg", t, ifElse(usesG(onward), memAfter(at("loc", onward)), num(0))))
  let passive = follow("jumpP", num(0))
  action("StartPassive", ["t"],                   # up to its first suspension
    all(isFree, neg(v("started"))),
    set("started", tru()), set("since", gen), set("first", passive), set("now", passive),
    set("done", num(1)), setAt("log", num(1), step(passive, num(1))))
  let state = follow("jumpS", v("now"))           # the frame holds the next state
  let position = plus(v("done"), num(1))
  action("ResumePassive", ["t"],
    all(isFree, v("started"), lt(v("done"), stepCount(v("now"))),
        lt(v("done"), stepCount(state))),
    set("now", state), set("done", position), setAt("log", position, step(state, position)))

  # `maybeHotCodeReload`: it reads the request, answers, and waits as long as the answer
  # stands. Two steps, as nifexec can give up between them. Another thread can be faster,
  # and then it waits for the same reload.
  action("SeeAsk", ["t"], all(isFree, neg(at("inF", t)), neq(v("ask"), num(0))),
    setAt("call", t, lit("seen")))
  action("Answer", ["t"], all(isRunning, callIs(t, "seen")),
    setAt("call", t, lit("waits")),
    set("ask", ifElse(any(eq(v("ask"), num(Wanted)), isOff(gPlainAnswer)), num(Answered), v("ask"))))
  action("GoOn", ["t"], all(isRunning, callIs(t, "waits"), neq(v("ask"), num(Answered))),
    setAt("call", t, lit("out")))

  # ---- the runner: the procs of tracedthreads.nim, run on all they can be given ----
  const
    Held = 1.cint             # stands for the signal the thread was stopped with
    New = 2.cint              # and for the one it reports
  let
    report = at("report", t)
    ofThread = @[at("known", t), at("due", t), at("stopped", t),
                 exists("w", "Signals", at("held", t, w))]
    ofReport = @[v("stopping"), eq(report, num(clone)),
                 any(eq(report, num(Stop)), eq(report, num(birth)))]
  func thread(given: seq[bool]): TracedThread =
    TracedThread(known: given[0], due: given[1], stopped: given[2],
                 signal: if given[3]: Held else: 0)
  func truth(b: bool): Expr = (if b: tru() else: fls())
  func signalled(signal: cint): Expr =            # whether it is y
    case signal
    of Held: at("held", t, y)
    of New: eq(report, y)
    else: fls()
  func arrives(signal: Expr): Expr =              # the new number of times that x arrived
    ifElse(all(signal, lt(at("delivered", x), num(2))),
           plus(at("delivered", x), num(1)), at("delivered", x))

  type Served = tuple[thread: TracedThread; answer: Answer]
  func serve(given: seq[bool]): Served =
    result.thread = thread(given)
    let what = if given[5]: hasStarted elif given[6]: gotStop else: gotSignal
    let stopping = given[4] and (result.thread.known or off != gNewborn)
    result.answer = reported(result.thread, what, New, stopping)
  func served(field: proc (r: Served): Expr {.noSideEffect.}): Expr =
    table(ofThread & ofReport, proc (given: seq[bool]): Expr = field(serve(given)))
  action("Serve", ["t"], all(any(rpc("idle"), rpc("drain")), neq(report, num(noReport))),
    setAt("report", t, num(noReport)),
    setAt("known", t, served(proc (r: Served): Expr = truth(r.thread.known))),
    setAt("due", t, served(proc (r: Served): Expr = truth(r.thread.due))),
    setAt("stopped", t, served(proc (r: Served): Expr = truth(r.thread.stopped))),
    set("held", ifElse(eq(x, t),
      served(proc (r: Served): Expr = signalled(r.thread.signal)), at("held", x, y))),
    setAt("os", t, served(proc (r: Served): Expr =
      (if r.answer == stay: at("os", t) else: lit("run")))),
    set("delivered", arrives(all(eq(report, x),
      served(proc (r: Served): Expr = truth(r.answer == goOnWithSignal))))))

  # ---- the runner: stopAll ----
  action("BeginStop", [],
    all(rpc("idle"), any(lt(gen, num(s.patches)), lt(v("tries"), num(s.refusals)), neg(phase("none")))),
    set("rpc", lit("kill")), set("stopping", tru()),
    set("toDo", at("known", x)))
  let isSent = table(ofThread, proc (given: seq[bool]): Expr =
    var th = thread(given)
    truth(needsStop(th) or off == gSendAgain))
  let isDue = table(ofThread, proc (given: seq[bool]): Expr =
    var th = thread(given)
    discard needsStop(th)
    truth(th.due))
  action("Kill", ["t"], all(rpc("kill"), at("toDo", t)),
    setAt("toDo", t, fls()),
    setAt("due", t, ifElse(live(t), isDue, at("due", t))),
    setAt("pending", t, num(Stop), any(at("pending", t, num(Stop)), all(live(t), isSent))),
    set("rpc", ifElse(exists("w", "Threads", all(neq(w, t), at("toDo", w))),
                      lit("kill"), lit("drain"))))
  func now(name: string): Expr =
    case setsOf(name).len
    of 0: v(name)
    of 1: at(name, x)
    else: at(name, x, y)
  var keep = @[set("rpc", lit("decide"))]
  for name in Copied: keep.add set(name & "Was", now(name))
  action("AllStopped", [],                        # the end of its loop, by /proc/pid/task
    all(rpc("drain"), any(isOff(gNoWait), forall("w", "Threads",
      implies(all(live(w), any(isOn(gKnownOnly), at("known", w))), at("stopped", w))))),
    keep)

  # ---- the runner: refuse, or apply and redirect ----
  let toResume = @[set("rpc", lit("resume")), set("stopping", fls()),
                   set("toDo", at("stopped", x))]
  if s.asks > 0:                                  # awaitCall and release
    action("Ask", [], all(rpc("decide"), phase("none")),
      @[set("ask", num(Wanted)), set("phase", lit("asked"))] & toResume)
    action("Look", [], all(rpc("decide"), phase("asked")),
      @[set("phase", ifElse(eq(v("ask"), num(Answered)), lit("answered"), lit("asked")))] & toResume)
    action("GiveUp", [],                          # its last look was not long ago
      all(rpc("idle"), phase("asked")), set("phase", lit("gaveUp")))
    action("Release", [], all(rpc("decide"), phase("over")),
      @[set("ask", if off == gNoRelease: v("ask") else: num(0)), set("phase", lit("none"))] & toResume)
  let mayDecide = all(rpc("decide"),
    if s.asks > 0: any(phase("answered"), phase("gaveUp")) else: phase("none"))
  let decided = set("phase", if s.asks > 0: lit("over") else: v("phase"))
  action("Refuse", [],                            # an obstacle, or a missing import
    all(mayDecide, lt(v("tries"), num(s.refusals))),
    @[decided, set("tries", plus(v("tries"), num(1))),
      set("jumpF", ifElse(all(isOff(gRefuseLate), eq(x, gen), lt(gen, num(s.patches))),
                          next, at("jumpF", x)))] & toResume)
  # Whether the new version uses the global, and whether the loop of the version before
  # leads to it (a loop of the same state), is up to the source.
  func obstacle(loopOn: bool): Expr =
    # Checker.sees: the version a stopped thread is in uses the global, or the one
    # where its loop goes on, if that is old. The loop of the newest one leads to the
    # new version when loopOn, which is new code.
    let wv = at("ver", w)
    var onward = wv
    for i in 1 .. s.patches:
      onward = if loopOn: ifElse(eq(onward, gen), next, at("jumpL", onward))
               else: at("jumpL", onward)
    let reached = all(isOn(gLoopUnseen), neq(onward, wv), le(onward, gen), usesG(onward))
    exists("w", "Threads", all(at("stopped", w), at("inF", w), any(usesG(wv), reached)))
  for usesNew in [false, true]:
    for loopOn in [false, true]:
      if s.loops == 0 and (loopOn or not usesNew): continue
      let suffix = (if usesNew: "" else: "Unused") & (if loopOn: "Loop" else: "")
      let code = @[setAt("uses", next, truth(usesNew)),
                   setAt("jumpL", gen, if loopOn: next else: gen)]
      action("Apply" & suffix, [],                # the global stays where it is
        all(mayDecide, lt(gen, num(s.patches))),
        @[decided, set("rpc", lit("jump")), set("gen", next), setAt("loc", next, at("loc", gen))] & code)
      action("ApplyMove" & suffix, [],            # its type changed: moveGlobals
        all(mayDecide, lt(gen, num(s.patches)),
            any(neg(obstacle(loopOn)), isOff(gNoObstacle))),
        @[decided, set("rpc", lit("jump")), set("gen", next), setAt("loc", next, next),
          set("mem", ifElse(eq(x, next), at("mem", at("loc", gen), y), at("mem", x, y)))] & code)
  func jumpIf(name: string; cond: Expr): Update =
    # The entry of the version before the newest one becomes a jump to the newest.
    set(name, ifElse(all(cond, eq(plus(x, num(1)), gen)), gen, at(name, x)))
  action("Redirect", [], rpc("jump"),             # none between the states of a passive proc
    @[jumpIf("jumpF", isOn(gNoJump)), jumpIf("jumpP", isOn(gNoPassiveJump)),
      jumpIf("jumpS", isOff(gStateJumps))] & toResume)

  # ---- the runner: resumeAll ----
  type Resumed = tuple[thread: TracedThread; signal: cint]
  func resumed(field: proc (r: Resumed): Expr {.noSideEffect.}): Expr =
    table(ofThread, proc (given: seq[bool]): Expr =
      var r: Resumed
      r.thread = thread(given)
      let before = r.thread.signal
      r.signal = resume(r.thread)
      if off == gGiveBack: r.signal = 0
      if off == gKeepsHeld: r.thread.signal = before
      field(r))
  action("ResumeOne", ["t"], all(rpc("resume"), at("stopped", t)),
    setAt("os", t, lit("run")),
    setAt("stopped", t, resumed(proc (r: Resumed): Expr = truth(r.thread.stopped))),
    set("held", ifElse(eq(x, t),
      resumed(proc (r: Resumed): Expr = signalled(r.thread.signal)), at("held", x, y))),
    set("delivered", arrives(all(at("held", t, x),
      resumed(proc (r: Resumed): Expr = truth(r.signal == Held))))))
  var forget = @[set("rpc", lit("idle")), set("toDo", fls())]
  for name in Copied: forget.add set(name & "Was", num(0))
  action("Resumed", [], all(rpc("resume"), neg(exists("w", "Threads", at("stopped", w)))), forget)

  # ---- what has to hold ----
  func everyThread(body: Expr): Expr = forall("t", "Threads", body)
  let
    underway = exists("t", "Threads", any(at("pending", t, sg), eq(report, sg), at("held", t, sg)))
    stopPending = at("pending", t, num(Stop))
    stopReported = eq(report, num(Stop))
    ofProgram = neq(sg, num(Stop))
  var same: seq[Expr] = @[]
  for name in Copied:
    var isSame = eq(now(name), now(name & "Was"))
    let sets = setsOf(name)
    for i in countdown(sets.high, 0): isSame = forall(["x", "y"][i], sets[i], isSame)
    same.add isSame

  # 1. While the runner decides and writes, no thread runs.
  lines.add def("NobodyRuns", implies(any(rpc("decide"), rpc("jump")), everyThread(neg(isRunning))))
  # 1b. A thread that is not stopped yet will be: it runs and a SIGSTOP is on its
  #     way, or it has something to report. Without it stopAll waits for ever.
  lines.add def("WillStop", implies(rpc("drain"), everyThread(implies(live(t),
    any(at("stopped", t), all(isRunning, stopPending), neq(report, num(noReport)))))))
  # A SIGSTOP that nobody waits for would reach the program and stop it for good.
  lines.add def("NoStrayStop", everyThread(implies(live(t), all(
    implies(any(stopPending, stopReported), at("due", t)),
    neg(all(stopPending, stopReported))))))
  # 2. A signal arrives once. What was sent to a thread that ended is gone, as ever.
  lines.add def("SignalsOnce", forall("s", "Signals", implies(ofProgram,
    all(le(at("delivered", sg), num(1)),
        implies(eq(at("delivered", sg), num(1)), neg(underway))))))
  lines.add def("SignalsKept", forall("s", "Signals", implies(
    all(ofProgram, eq(at("delivered", sg), num(0)),
        exists("w", "Threads", all(eq(at("target", sg), w), live(w)))),
    underway)))
  # 3. A passive call does the steps of the version it was started in, in order.
  lines.add def("PassiveFinishes", all(le(v("done"), stepCount(v("first"))),
    forall("i", "Steps", implies(le(p("i"), v("done")),
      eq(at("log", p("i")), step(v("first"), p("i")))))))
  # 4. A refused reload changes nothing, up to the moment the first thread goes on.
  lines.add def("RefusedIsUnchanged", implies(
    all(rpc("resume"), eq(gen, v("genWas")), everyThread(eq(at("toDo", t), at("stopped", t)))),
    all(same)))
  # 5. A call that starts after a patch runs the new version.
  lines.add def("NewCallsAreNew", all(
    everyThread(implies(at("inF", t), eq(at("began", t), at("entered", t)))),
    implies(v("started"), eq(v("first"), v("since")))))
  # A global keeps its value when it moves, and no update gets lost.
  lines.add def("CountersRight", everyThread(implies(neg(at("inF", t)),
    eq(at("mem", at("loc", gen), t), at("adds", t)))))

  # 6. A thread waits in `maybeHotCodeReload` only as long as there is a reload, or it
  #    would wait for ever, and an answer comes from a thread that waits.
  lines.add def("NobodyIsLeft", implies(phase("none"), eq(v("ask"), num(0))))
  lines.add def("SomebodyWaits", implies(eq(v("ask"), num(Answered)),
    exists("w", "Threads", all(live(w), callIs(w, "waits")))))

  # ---- probes: each has to break, or the model never gets there ----
  lines.add def("NoBirthInStop", implies(rpc("drain"),
    everyThread(any(at("known", t), neq(report, num(birth))))))
  lines.add def("NoSignalInStop", everyThread(forall("s", "Signals", neg(at("held", t, sg)))))
  lines.add def("NoLateStop", implies(rpc("idle"), everyThread(neg(at("due", t)))))
  lines.add def("NoMove", forall("x", "Versions", eq(at("loc", x), num(0))))
  lines.add def("NoOldPassive", neg(all(v("started"), lt(v("first"), gen),
    eq(v("done"), stepCount(v("first"))))))
  lines.add def("NoOldF", everyThread(neg(all(at("inF", t), lt(at("ver", t), gen), isRunning))))
  lines.add def("NoRefusal", eq(v("tries"), num(0)))
  lines.add def("NoLoopOn", everyThread(neg(lt(at("began", t), at("ver", t)))))
  lines.add def("NoAnswer", neg(phase("answered")))
  lines.add def("NoLateAnswer", neg(all(phase("gaveUp"), eq(v("ask"), num(Answered)))))
  lines.add def("NoNextAsk", everyThread(neg(all(callIs(t, "waits"), eq(v("ask"), num(Wanted))))))
  lines.add def("NoNewPassive", neg(all(v("started"), lt(num(0), v("since")))))

  lines.add def("Next", any(actions))
  lines.add $node("spec", node("always-stutter", v("Init"), v("Next"), node("tuple", uses)))
  lines.add $node("check", v("TypeOK"))           # the runner selects with --check:
  result = lines.join("\n") & ")"

proc main() =
  var off = gNone
  var sizes = Sizes(threads: 2, patches: 2, refusals: 1, signals: 1, calls: 1)
  try:
    if paramCount() notin [0, 1, 6, 7, 8]: raise newException(ValueError, "wrong number of arguments")
    if paramCount() >= 1: off = parseEnum[Guard](paramStr(1))
    if paramCount() >= 6:
      sizes = Sizes(threads: parseInt(paramStr(2)), patches: parseInt(paramStr(3)),
                    refusals: parseInt(paramStr(4)), signals: parseInt(paramStr(5)),
                    calls: parseInt(paramStr(6)))
    if paramCount() >= 7: sizes.loops = parseInt(paramStr(7))
    if paramCount() == 8: sizes.asks = parseInt(paramStr(8))
  except ValueError as e:
    quit "live_patch: " & e.msg & "\nusage: live_patch [guard [threads patches refusals signals calls [loops [asks]]]]"
  echo livePatch(sizes, off)

main()
