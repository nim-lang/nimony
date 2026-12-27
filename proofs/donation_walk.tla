---- MODULE donation_walk ----
\* TLA+ model of the ANALYSER half of arkham's last-use register donation
\* (#3563): which reads of a local may give its register away. The code is the
\* symbol branch of `analyse` (src/arkham/core/analyser.nim, `firstInUnit`) and
\* `iterStmts`; grep MODEL: there.
\*
\* The walk visits a proc in textual order. For each local it keeps the start of
\* the statement of its latest mention (`lastUnit`), the first mention in that
\* statement (`firstInUnit`) and the precise last use (`lastUsePos`). A third
\* mention in the statement, or one a loop back-edge carries, sets `firstInUnit`
\* to -1. What survives the walk is the DONATION SET: the one or two mentions in
\* the statement of the last use. The planner lets each of them donate once the
\* other has been read (`donates`, `donateDone`; that half is donation_emit.tla).
\*
\* What the emitter relies on, and what this model checks (`SafeOrder`): on every
\* path through the proc, the x-read that follows a read in the donation set,
\* before x is declared anew, is the OTHER member of the set, and that member is
\* either in the same expression tree (where `donateDone` orders the two
\* dynamically) or textually later (so it has not been emitted when the earlier
\* one asks, and the earlier one keeps its register).
\*
\* Programs: statement lists of expression statements, `if c1: body elif c2`
\* and `while c: body`, nested two deep; x declared before everything, or inside
\* a loop that runs the whole program (`inLoop`: every iteration declares x anew,
\* `declLoopDepth` = 1). A tree is abstracted to its number of x mentions. Paths
\* are not unrolled: control flow is a regular language over x-reads, and the
\* model computes the FOLLOW relation of that language (which read can come
\* directly after which), so a loop iterates any number of times.
\*
\* Bug injection (`Bug`, proofs/run_donation_tlc.sh):
\*   "noThird"    a third mention in the statement does not clear `firstInUnit` -> SafeOrder
\*   "noLoopExt"  the walk ignores the loop back-edge (`loopExtended`)            -> SafeOrder
\*   "noRestore"  `iterStmts` does not restore `stmtStart` after a nested list
\*                (margin, see README)

EXTENDS Integers, Sequences, FiniteSets

CONSTANT Bug
Bugs == {"none", "noThird", "noLoopExt", "noRestore"}
ASSUME Bug \in Bugs

Max(a, b) == IF a > b THEN a ELSE b
Range(s) == {s[i] : i \in 1..Len(s)}

\* ---- programs -----------------------------------------------------------------
\* One record shape for every statement (TLC compares them in sets).
St(k, n, c1, c2, body) == [k |-> k, n |-> n, c1 |-> c1, c2 |-> c2, body |-> body]
Ex(n)          == St("expr", n, 0, 0, <<>>)
IfS(c1, b, c2) == St("if", 0, c1, c2, b)
Wh(c, b)       == St("while", 0, c, 0, b)

Conds == 0..1
Stmt1 == {Ex(n) : n \in 0..2} \cup
         {IfS(c1, <<Ex(n)>>, c2) : c1 \in Conds, n \in 0..2, c2 \in Conds} \cup
         {Wh(c, <<Ex(n)>>) : c \in Conds, n \in 0..2}
Body1 == {<<s>> : s \in Stmt1}
Body2 == {<<s, t>> : s \in Stmt1, t \in Stmt1}
Stmt2(B) == {Ex(n) : n \in 0..3} \cup
            {IfS(c1, b, c2) : c1 \in Conds, b \in B, c2 \in Conds} \cup
            {Wh(c, b) : c \in Conds, b \in B}
Programs ==
    {[inLoop |-> l, body |-> <<s>>] : l \in BOOLEAN, s \in Stmt2(Body1 \cup Body2)} \cup
    {[inLoop |-> l, body |-> <<s, t>>] : l \in BOOLEAN, s \in Stmt2(Body1), t \in Stmt2(Body1)}

VARIABLES prog, ann, fact, info
vars == <<prog, ann, fact, info>>

\* ---- the textual walk: every mention with its statement, tree and loops --------
\* `cur` is `stmtStart[^1]`; `iterStmts` sets it per child statement and restores
\* it after the list (MODEL: iterStmts). Annotated statements carry the mention
\* ids of their trees (`i1`, `i2`); ids are textual order.
Tree(k, st) ==
    [ids |-> [i \in 1..k |-> Len(st.ms) + i],
     st  |-> [st EXCEPT !.ms = @ \o [i \in 1..k |-> [tree |-> st.t + 1, unit |-> st.cur,
                                                      stack |-> st.stack]],
                        !.t = @ + 1]]
ASt(k, i1, i2, body) == [k |-> k, i1 |-> i1, i2 |-> i2, body |-> body]

RECURSIVE AnnS(_, _), AnnL(_, _), AnnList(_, _)
AnnS(s, st) ==
    CASE s.k = "expr" ->
           LET x == Tree(s.n, st) IN [a |-> ASt("expr", x.ids, <<>>, <<>>), st |-> x.st]
      [] s.k = "if" ->
           LET x1 == Tree(s.c1, st)
               b  == AnnList(s.body, x1.st)
               x2 == Tree(s.c2, b.st)           \* the elif condition: after the arm
           IN [a |-> ASt("if", x1.ids, x2.ids, b.a), st |-> x2.st]
      [] s.k = "while" ->
           LET lid == st.lp + 1
               x1  == Tree(s.c1, [st EXCEPT !.lp = lid, !.stack = Append(@, lid)])
               b   == AnnList(s.body, x1.st)
           IN [a |-> ASt("while", x1.ids, <<>>, b.a), st |-> [b.st EXCEPT !.stack = st.stack]]
AnnL(l, st) ==
    IF l = <<>> THEN [a |-> <<>>, st |-> st]
    ELSE LET u == st.u + 1
             h == AnnS(Head(l), [st EXCEPT !.u = u, !.cur = u])
             r == AnnL(Tail(l), h.st)
         IN [a |-> <<h.a>> \o r.a, st |-> r.st]
AnnList(l, st) ==
    LET r == AnnL(l, st)
    IN [a |-> r.a, st |-> IF Bug = "noRestore" THEN r.st ELSE [r.st EXCEPT !.cur = st.cur]]

Annotate(p) ==
    AnnList(p.body, [ms |-> <<>>, t |-> 0, u |-> 0, cur |-> 0, lp |-> 0,
                     stack |-> IF p.inLoop THEN <<0>> ELSE <<>>])

\* ---- the analyser's update rule (MODEL: analyser.nim, symbol branch) -------------
\* Token positions: mention i sits at 2i+2 (positions are > 0); a loop ends at an
\* odd position past its last mention, the `hi` a back-edge extends a use to.
DeclDepth(p) == IF p.inLoop THEN 1 ELSE 0
Pos(i) == 2 * i + 2
Fold(p, ms) ==
    LET n == Len(ms)
        Ext(i) == Len(ms[i].stack) > DeclDepth(p)
        LoopEnd(l) == 2 * (CHOOSE j \in 1..n : l \in Range(ms[j].stack) /\
                                  \A k \in 1..n : l \in Range(ms[k].stack) => k <= j) + 3
        Hi(i) == IF Ext(i) /\ Bug # "noLoopExt" THEN LoopEnd(ms[i].stack[DeclDepth(p) + 1]) ELSE Pos(i)
        Step(i, e) ==
            LET u   == ms[i].unit
                ext == Ext(i) /\ Bug # "noLoopExt"
                e1  == IF e.lastUnit # u
                       THEN [e EXCEPT !.lastUnit = u, !.first = IF ext THEN -1 ELSE Pos(i)]
                       ELSE IF ext \/ (e.last # e.first /\ Bug # "noThird")
                       THEN [e EXCEPT !.first = -1]
                       ELSE e
            IN [e1 EXCEPT !.last = Max(e.last, Hi(i))]
        RECURSIVE Walk(_, _)
        Walk(i, e) == IF i > n THEN e ELSE Walk(i + 1, Step(i, e))
    IN Walk(1, [lastUnit |-> 0, first |-> 0, last |-> 0])

\* The donation set as the planner builds it (MODEL: planDonations): the mentions
\* at `firstInUnit` and `lastUsePos`, each waiting on the other. A partner that is
\* no mention (an odd position) is never read, so its mention never donates.
IsMention(q) == q > 0 /\ q % 2 = 0
Donating(f) ==
    IF f.first <= 0 THEN {}
    ELSE IF f.first = f.last THEN {(f.first - 2) \div 2}
    ELSE IF IsMention(f.first) /\ IsMention(f.last)
         THEN {(f.first - 2) \div 2, (f.last - 2) \div 2}
    ELSE {}

\* ---- control flow: the follow relation of the x-reads ---------------------------
\* Event 0 is a fresh declaration of x (an iteration of the `inLoop` loop).
Lang(fst, lst, nul, fol) == [fst |-> fst, lst |-> lst, nul |-> nul, fol |-> fol]
Word(w) == IF w = <<>> THEN Lang({}, {}, TRUE, {})
           ELSE Lang({w[1]}, {w[Len(w)]}, FALSE, {<<w[i], w[i + 1]>> : i \in 1..Len(w) - 1})
Cat(a, b) == Lang(a.fst \cup (IF a.nul THEN b.fst ELSE {}),
                  b.lst \cup (IF b.nul THEN a.lst ELSE {}),
                  a.nul /\ b.nul,
                  a.fol \cup b.fol \cup (a.lst \X b.fst))
Alt(a, b) == Lang(a.fst \cup b.fst, a.lst \cup b.lst, a.nul \/ b.nul, a.fol \cup b.fol)
Star(a) == Lang(a.fst, a.lst, TRUE, a.fol \cup (a.lst \X a.fst))

RECURSIVE FlowS(_), FlowL(_)
FlowS(s) ==
    CASE s.k = "expr"  -> Word(s.i1)
      [] s.k = "if"    -> Cat(Word(s.i1), Alt(FlowL(s.body), Word(s.i2)))
      [] s.k = "while" -> Cat(Word(s.i1), Star(Cat(FlowL(s.body), Word(s.i1))))
FlowL(l) == IF l = <<>> THEN Word(<<>>) ELSE Cat(FlowS(Head(l)), FlowL(Tail(l)))
Flow(p, a) ==
    IF p.inLoop THEN LET once == Cat(Word(<<0>>), FlowL(a)) IN Cat(once, Star(once))
    ELSE FlowL(a)

Init ==
    /\ prog \in Programs
    /\ ann = Annotate(prog)
    /\ fact = Fold(prog, ann.st.ms)
    /\ info = Flow(prog, ann.a)
Next == UNCHANGED vars
Spec == Init /\ [][Next]_vars

\* ---- properties ---------------------------------------------------------------------
D == Donating(fact)
TreeOf(i) == ann.st.ms[i].tree
SafeOrder ==
    \A pr \in info.fol :
        (pr[1] \in D /\ pr[2] # 0) =>
            /\ pr[2] \in D
            /\ pr[2] # pr[1]
            /\ TreeOf(pr[2]) = TreeOf(pr[1]) \/ pr[2] > pr[1]
\* At most two donors, and when there are two the planner pairs them.
AtMostTwo == Cardinality(D) <= 2

\* Probes, expected to FAIL (the paths are reached).
NoDonation  == D = {}
NoPair      == Cardinality(D) < 2
NoCrossTree == \A a, b \in D : TreeOf(a) = TreeOf(b)
NoLoopDecl  == prog.inLoop => D = {}
====
