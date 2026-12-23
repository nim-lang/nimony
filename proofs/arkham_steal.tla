---- MODULE arkham_steal ----
\* TLA+ model of borrowing a register in the middle of emission (core/steal.nim, and
\* `takeStolen`/`returnStolen` in both back ends). grep MODEL: in src/arkham.
\*
\* The emitter is a stack of STEPS (`enterStep`/`leaveStep`): each computes one value and
\* may start another one before it is done. A step holds registers with values in them,
\* and may have reserved some that are still empty. When it needs one and none is free it
\* takes a register whose value nobody looks at before the step is over:
\*   - the home of a local the step has not read (`stepReads`); reads of the local from
\*     then on go to the slot (`callerSaveActive`);
\*   - a temporary of an enclosing step (`stepHeld`);
\*   - a register an enclosing step reserved and did not fill (`reservedPick`); nothing
\*     to save.
\* `Release` ends the loan: value and owner are back as they were.
\*
\* Branches: the code between a jump and its label is emitted on one path and skipped on
\* the other. While `skip`, the emitter's bookkeeping goes on and the machine state does
\* not. At the label both paths must agree, which is what `noteJump`/`noteLabel` check.
\*
\* Checked: every value is where the emitter believes it is, at every moment (`Safe`),
\* and a step that still needs a register gets one (`Total`), given that the machine has
\* as many as ONE step holds and reads. The nesting depth does not matter.
EXTENDS Naturals, Sequences, FiniteSets, TLC

CONSTANTS Regs, Locals, MaxDepth,
          Need,     \* how many registers one step holds at most
          MaxReads, \* how many locals one step reads from their registers at most
          Bug       \* "none" or the name of an injected bug

VARIABLES own,    \* register -> its owner as the emitter sees it, or Free
          filled, \* registers with a value in them (an owner may have only reserved one)
          mem,    \* register -> the value the machine has in it
          stack,  \* the steps: [reads: set of registers, loans: set of loans, each with the
                  \* value that waits in its slot]
          jump    \* what the emitter had at the open jump, if there is one

vars == <<own, filled, mem, stack, jump>>

Symmetry == Permutations(Regs) \cup Permutations(Locals)

Free == <<"free">>
Junk == <<"junk">>
Loc(l) == <<"local", l>>
Tmp(d) == <<"step", d>>

D == Len(stack)
Top == stack[D]
Skipped == jump.open /\ jump.taken
NoJump == [open |-> FALSE, taken |-> FALSE, depth |-> 0, own |-> <<>>, filled |-> {},
           loans |-> {}]

\* The value the owner of `r` put there. One token per owner and register is enough: a
\* step is over before the next one of its depth starts.
Val(o, r) == IF o[1] = "local" THEN o ELSE <<"tmp", o[2], r>>

AllLoans == UNION {stack[d].loans : d \in 1..D}
Held == {r \in Regs : own[r] = Tmp(D)}
IsFree(r) == own[r] = Free

Write(m, r, v) == IF Skipped THEN m ELSE [m EXCEPT ![r] = v]
SetTop(s) == [stack EXCEPT ![D] = s]

Init ==
  \E home \in [Locals -> Regs] :
    /\ \A a, b \in Locals : a # b => home[a] # home[b]
    /\ own = [r \in Regs |-> IF \E l \in Locals : home[l] = r
                             THEN Loc(CHOOSE l \in Locals : home[l] = r) ELSE Free]
    /\ filled = {home[l] : l \in Locals}
    /\ mem = [r \in Regs |-> IF \E l \in Locals : home[l] = r
                             THEN Loc(CHOOSE l \in Locals : home[l] = r) ELSE Junk]
    /\ stack = <<[reads |-> {}, loans |-> {}]>>
    /\ jump = NoJump

\* ---- one step ----

Enter ==
  /\ D < MaxDepth
  /\ stack' = Append(stack, [reads |-> {}, loans |-> {}])
  /\ UNCHANGED <<own, filled, mem, jump>>

Leave ==
  /\ D > 1
  /\ (Held = {} \/ Bug = "keepLoan")     \* a loan ends with its register, so none is left
  /\ ~jump.open \/ jump.depth < D
  /\ stack' = SubSeq(stack, 1, D - 1)
  /\ UNCHANGED <<own, filled, mem, jump>>

\* The step reads a local where its home is; the register must stay until the step ends.
Read(r) ==
  /\ own[r][1] = "local"
  /\ Cardinality(Top.reads \cup {r}) <= MaxReads
  /\ stack' = SetTop([Top EXCEPT !.reads = @ \cup {r}])
  /\ UNCHANGED <<own, filled, mem, jump>>

CanTake == Cardinality(Held) < Need

Reserve(r) ==
  /\ CanTake /\ IsFree(r)
  /\ own' = [own EXCEPT ![r] = Tmp(D)]
  /\ UNCHANGED <<filled, mem, stack, jump>>

Fill(r) ==
  /\ own[r] = Tmp(D) /\ r \notin filled
  /\ filled' = filled \cup {r}
  /\ mem' = Write(mem, r, Val(Tmp(D), r))
  /\ UNCHANGED <<own, stack, jump>>

NoneFree == \A r \in Regs : ~IsFree(r)

\* `stealable` and `reservedPick`.
Lendable(r) ==
  /\ own[r] # Free /\ own[r] # Tmp(D)
  /\ (r \notin Top.reads \/ Bug = "stealRead")

Borrow(r) ==
  /\ CanTake /\ NoneFree /\ Lendable(r)
  /\ LET save == r \in filled
         loan == [r |-> r, owner |-> own[r], saved |-> save,
                  val |-> IF Skipped \/ ~save THEN Junk ELSE mem[r]]
     IN stack' = SetTop([Top EXCEPT !.loans = @ \cup {loan}])
  /\ own' = [own EXCEPT ![r] = Tmp(D)]
  /\ filled' = filled \ {r}
  /\ UNCHANGED <<mem, jump>>

\* The loan that ends with `r`: the step's own. A register can be lent several times over
\* (reserved by one step, lent to a second, stolen by a third); then it is the last one.
LoanHolder(r) ==
  LET ds == {d \in 1..D : \E l \in stack[d].loans : l.r = r}
  IN IF Bug = "oldestLoan" /\ ds # {} THEN CHOOSE d \in ds : \A e \in ds : d <= e ELSE D

LoanOf(r) == CHOOSE l \in stack[LoanHolder(r)].loans : l.r = r

\* `unbindTemp`. Loans of one step can end in any order.
Release(r) ==
  /\ own[r] = Tmp(D)
  /\ IF \E l \in stack[LoanHolder(r)].loans : l.r = r
     THEN LET l == LoanOf(r) IN
          /\ own' = [own EXCEPT ![r] = IF Bug = "freeTwice" THEN Free ELSE l.owner]
          /\ filled' = IF l.saved /\ Bug # "freeTwice" THEN filled \cup {r} ELSE filled \ {r}
          /\ mem' = IF l.saved THEN Write(mem, r, l.val) ELSE mem
          /\ stack' = [stack EXCEPT ![LoanHolder(r)].loans = @ \ {l}]
     ELSE /\ own' = [own EXCEPT ![r] = Free]
          /\ filled' = filled \ {r}
          /\ UNCHANGED <<mem, stack>>
  /\ UNCHANGED jump

\* ---- branches ----

Jump ==
  /\ ~jump.open
  /\ \E t \in BOOLEAN :
       jump' = [open |-> TRUE, taken |-> t, depth |-> D, own |-> own, filled |-> filled,
                loans |-> Top.loans]
  /\ UNCHANGED <<own, filled, mem, stack>>

Label ==
  /\ jump.open /\ jump.depth = D
  /\ (jump.loans = Top.loans \/ Bug = "borrowAcrossJump")
  \* What was put into a register in between is there on one path only.
  /\ Held \cap filled \subseteq jump.filled
  /\ \A r \in Held : jump.own[r] = Tmp(D) \/ Bug = "borrowAcrossJump"
  /\ jump' = NoJump
  /\ UNCHANGED <<own, filled, mem, stack>>

Next ==
  \/ Enter \/ Leave \/ Jump \/ Label
  \/ \E r \in Regs : Read(r) \/ Reserve(r) \/ Fill(r) \/ Borrow(r) \/ Release(r)

Spec == Init /\ [][Next]_vars

\* ---- what must hold ----

\* On the skipped path nothing is claimed about what was computed after the jump: that
\* holds again at the label.
Claimed(r) == ~Skipped \/ (r \in jump.filled /\ own[r] = jump.own[r])

Safe ==
  /\ \A r \in filled : Claimed(r) => mem[r] = Val(own[r], r)
  /\ ~jump.open => \A l \in AllLoans : l.saved => l.val = Val(l.owner, l.r)

\* No local is lost: it is in its register, or a loan says where it waits.
LocalsFound ==
  \A l \in Locals :
    \/ \E r \in Regs : own[r] = Loc(l)
    \/ \E x \in AllLoans : x.owner = Loc(l)

\* What a step reads stays put while the step runs.
ReadsStay == \A r \in Top.reads : own[r][1] = "local"

Total == CanTake => \E r \in Regs : IsFree(r) \/ Lendable(r)

\* Probes: each must be violated, or the model never gets there.
NoNestedLoan == \A d \in 2..D : stack[d].loans = {} \/ stack[d - 1].loans = {}
NoLentReserve == \A l \in AllLoans : l.saved
NoLoanAtLabel == ~(jump.open /\ jump.loans # {} /\ jump.depth = D)
====
