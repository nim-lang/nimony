---- MODULE replan ----
\* TLA+ model of how arkham survives running out of registers (`replan.next`,
\* src/arkham/core/replan.nim; `outOfRegs` in both emit.nim; grep MODEL: in src/arkham).
\* A step that must have a register and finds none abandons the proc, which is planned
\* and emitted again with one more callee-saved register withheld from the locals.
\*
\* A proc is a chain of nested steps. A step computes a value of its own, evaluates the
\* step nested in it, and then takes all the registers it wants at once. The locals have
\* every register that is not withheld from them, except `idle` ones; so whether a step
\* gets its registers depends on `idle`, on what is withheld, and on what the ENCLOSING
\* steps hold at that moment.
\*
\*   NeverRefused  no proc needs more than the machine promises (`withheldBound`)
\*   Termination   every proc is emitted after finitely many attempts
\*   NoTrace       an attempt starts from the module state the first one started from
\*   Named         every constant the code refers to is in the emitted rodata
\*
\* The demand of a step is an INPUT, transcribed from the emitter: the model shows that
\* those demands suffice at any nesting, not that a step wants no more. That half is
\* tested (`ARKHAM_STRESS_HOSTILE`). Registers and module state do not interact, so the
\* runner checks deep nesting without constants and the rollback with little nesting.
\*
\* Bug injection (`Bug`, proofs/run_replan_tlc.sh):
\*   "hold"       with registers withheld, a value is still held in one
\*                across the nested evaluation                            -> NeverRefused
\*   "oneStep"    a[i][j][k][l] is still addressed in one step           -> NeverRefused
\*   "atomic"     a compare-exchange has its result and `expected` in
\*                registers of their own (found by asking for this model) -> NeverRefused
\*   "keepPool"   the constant pool survives the rodata it names         -> Named
\*   "keepLabels" the label counter is not set back                      -> NoTrace
\*   "sameAgain"  the next attempt withholds no more than the last       -> Termination

EXTENDS Integers, Sequences, FiniteSets

CONSTANTS
  Bridges,       \* registers no local ever has
  Callee,        \* callee-saved registers
  Bound,         \* `md.withheldBound`
  Depth, Procs,
  Consts,        \* the constants a step can use; 0: none
  Bug

ASSUME Bug \in {"none", "hold", "oneStep", "atomic", "keepPool", "keepLabels", "sameAgain"}

\* The hidden result pointer and the base of the stack arguments are taken first.
Avail == Callee - 2
Kinds == {"addr", "array", "atomic"}

VARIABLES phase, proc, prog, idle, reserve, lvl, held,
          pool, rodata, labels, mark, refs, code
vars == <<phase, proc, prog, idle, reserve, lvl, held,
          pool, rodata, labels, mark, refs, code>>

Min(a, b) == IF a < b THEN a ELSE b
Withheld == Min(reserve, Avail)
Tight == Withheld > 0                                \* `plan.withheld != {}`
Survivors == Min(Avail, idle + Withheld)             \* callee-saved ones without a local

\* `own`: registers that cannot be a bridge, because the step's instruction sequence
\* uses those itself. `any`: the others.
Demand(k) ==
  CASE k = "addr"   -> [own |-> 0, any |-> 5]        \* base, index, stride scratch, the
                                                     \* value, one of the enclosing step
    [] k = "array"  -> IF Tight /\ Bug # "oneStep" THEN [own |-> 0, any |-> 5]
                       ELSE [own |-> 0, any |-> 9]   \* index and scratch per dimension
    [] k = "atomic" -> IF Tight /\ Bug # "atomic" THEN [own |-> 2, any |-> 0]
                       ELSE [own |-> 4, any |-> 0]

Served(k) ==
  LET free == Survivors - held
      d == Demand(k)
  IN d.own <= free /\ d.any <= Bridges + free - d.own

Holds == ~Tight \/ Bug = "hold"                      \* across the nested evaluation

Init ==
  /\ phase = "next" /\ proc = 0 /\ prog = <<>> /\ idle = 0 /\ reserve = 0
  /\ lvl = 1 /\ held = 0
  /\ pool = {} /\ rodata = <<>> /\ labels = 0 /\ mark = <<{}, <<>>, 0>>
  /\ refs = {} /\ code = {}

NextProc ==
  /\ phase = "next" /\ proc < Procs
  /\ \E n \in 1..Depth : prog' \in [1..n -> [kind : Kinds, const : Consts]]
  /\ idle' \in 0..Avail
  /\ proc' = proc + 1 /\ phase' = "down" /\ reserve' = 0 /\ lvl' = 1 /\ held' = 0
  /\ mark' = <<pool, rodata, labels>> /\ refs' = {}
  /\ UNCHANGED <<pool, rodata, labels, code>>

Finish == phase = "next" /\ proc = Procs /\ phase' = "done"
          /\ UNCHANGED <<proc, prog, idle, reserve, lvl, held, pool, rodata, labels,
                         mark, refs, code>>

\* `floatConst`: the name of a constant is its index in the rodata.
UseConst(k) ==
  IF k = 0 THEN UNCHANGED <<pool, rodata, refs>>
  ELSE IF \E e \in pool : e[1] = k
  THEN /\ refs' = refs \cup {e \in pool : e[1] = k}
       /\ UNCHANGED <<pool, rodata>>
  ELSE LET e == <<k, Len(rodata) + 1>>
       IN pool' = pool \cup {e} /\ rodata' = Append(rodata, k) /\ refs' = refs \cup {e}

\* The step's own value, before the nested step is evaluated.
Down ==
  /\ phase = "down"
  /\ UseConst(prog[lvl].const)
  /\ labels' = labels + 1
  /\ IF lvl = Len(prog)
     THEN phase' = "up" /\ UNCHANGED <<lvl, held>>
     ELSE IF Holds /\ held >= Survivors
     THEN phase' = "dry" /\ UNCHANGED <<lvl, held>>
     ELSE /\ held' = IF Holds THEN held + 1 ELSE held
          /\ lvl' = lvl + 1 /\ UNCHANGED phase
  /\ UNCHANGED <<proc, prog, idle, reserve, mark, code>>

\* The step itself. `held` is what the enclosing steps hold; its own value is part of
\* its demand.
Up ==
  /\ phase = "up"
  /\ IF ~Served(prog[lvl].kind)
     THEN phase' = "dry" /\ UNCHANGED <<lvl, held, code>>
     ELSE IF lvl = 1
     THEN phase' = "next" /\ code' = code \cup refs /\ UNCHANGED <<lvl, held>>
     ELSE /\ lvl' = lvl - 1 /\ held' = (IF held > 0 THEN held - 1 ELSE 0)
          /\ UNCHANGED <<phase, code>>
  /\ UNCHANGED <<proc, prog, idle, reserve, pool, rodata, labels, mark, refs>>

\* `replan.next`.
Retry ==
  /\ phase = "dry" /\ reserve < Bound
  /\ reserve' = IF Bug = "sameAgain" THEN reserve ELSE reserve + 1
  /\ phase' = "down" /\ lvl' = 1 /\ held' = 0 /\ refs' = {}
  /\ pool' = IF Bug = "keepPool" THEN pool ELSE mark[1]
  /\ rodata' = mark[2]
  /\ labels' = IF Bug = "keepLabels" THEN labels ELSE mark[3]
  /\ UNCHANGED <<proc, prog, idle, mark, code>>

\* `outOfRegs` when `canReplan` is false: arkham fails, naming the step.
Refuse ==
  /\ phase = "dry" /\ reserve >= Bound /\ phase' = "refused"
  /\ UNCHANGED <<proc, prog, idle, reserve, lvl, held, pool, rodata, labels, mark,
                 refs, code>>

Next == NextProc \/ Finish \/ Down \/ Up \/ Retry \/ Refuse
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

NeverRefused == phase # "refused"
NoTrace == phase = "down" /\ lvl = 1 =>
             labels = mark[3] /\ (Bug = "keepPool" \/ <<pool, rodata>> = <<mark[1], mark[2]>>)
Named == \A r \in refs \cup code : r[2] <= Len(rodata) /\ rodata[r[2]] = r[1]
Termination == <>(phase \in {"done", "refused"})
====
