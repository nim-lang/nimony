---- MODULE donation_emit ----
\* TLA+ model of the EMITTER half of arkham's last-use register donation (#3563)
\* on x86-64: a read of a local x that the plan lists (`Plan.donates`) hands x's
\* register to the consuming expression as a temp (`takeDying`), which may then
\* compute in it. grep MODEL: in src/arkham.
\*
\* The protocol under test:
\*   - the planner (`planDonations`) lists the one or two mentions of x in the
\*     statement of its last use (donation_walk.tla shows that list is the right
\*     one) when x's home register survives what the STATEMENT does to fixed
\*     registers: a callee-saved home always; an argument register (rdi) only in
\*     a statement without a call; rdx without a call or div; rcx without a call
\*     or variable shift;
\*   - a mention donates only once the OTHER mention has been read
\*     (`donateDone`): `emitValue` of a tag records the mentions under it when it
\*     returns a COMPUTED value (a temp, an immediate, a pinned register), never
\*     when it returns a bare home, which a consumer may still read lazily.
\*
\* The emitter it runs against is `emitBin`'s two orders (vmgen's: operands
\* become LOCATIONS, a leaf is read where it lives, at placement):
\*   leaf op computed   the rhs accumulates first, then the leaf lhs folds in;
\*   otherwise          lhs location (a leaf stays put, a deferred memory leaf
\*                      keeps its index register), evacuated off a register the
\*                      rhs clobbers by ISA fiat; rhs location (a variable shift
\*                      count straight into rcx, asserting rcx holds no temp);
\*                      the result is the lhs temp (in place), else the rhs temp,
\*                      else a fresh one; `place` lhs, fold rhs.
\* `emitDivMod`: divisor into a register (never rax/rdx), dividend into rax,
\* cqo/idiv write rdx; it asserts that rdx holds no temp. A call marshals its
\* argument into rdi and clobbers every volatile register; temps that cross a
\* call are survivors (the allocator's business, not donation's). A no-op
\* conversion hands up its operand's location. A memory leaf `a[i]` reads its
\* index at the instruction that folds it; its index is emitted with a dont-care
\* destination or, `pinned`, reads the home in place.
\*
\* Every expression tree of up to MaxNodes nodes over those shapes, with one or
\* two mentions of x, against every home of x. The checked claim is RELATIVE:
\* where the same tree compiles correctly WITHOUT donation (and x's home obeys
\* the analyser's rules, `HomeRule = "analyser"`), it compiles correctly with it.
\* Values are identities: every read checks that its register still holds what
\* the emitter believes it holds.
\*
\* Bug injection (`Bug`, proofs/run_donation_tlc.sh):
\*   "noWait"   donate without waiting for the other mention      -> ReadsIntact
\*   "markAny"  `donateDone` also on a bare home (a lazy read)     -> ReadsIntact
\*   "callOk"   an argument-register home donates across a call    -> ReadsIntact
\*   "divOk"    an rdx home donates in a statement with a div      (see README)
\*   "shiftOk"  an rcx home donates with a variable shift          (see README)

EXTENDS Integers, Sequences, FiniteSets

CONSTANTS MaxNodes, Bug, HomeRule
Bugs == {"none", "noWait", "markAny", "callOk", "divOk", "shiftOk"}
ASSUME Bug \in Bugs /\ HomeRule \in {"analyser", "baseline"} /\ MaxNodes \in 1..7

\* ---- registers -------------------------------------------------------------------
\* x's possible homes: callee-saved (rbx), an argument register (rdi, a call-free
\* local's home), rdx (`DivRegOk`), rcx (`ShiftRegOk`). "y" is another local in a
\* callee-saved register; the pool registers are the emitter's temps.
Homes    == {"cs", "a", "d", "c"}
PoolSeq  == <<"t1", "t2", "t3", "t4", "t5", "t6">>
Regs     == Homes \cup {PoolSeq[i] : i \in 1..Len(PoolSeq)} \cup {"ax", "y"}
CallClob == {"a", "d", "c", "ax"}
NoPath   == <<0>>                     \* no other mention

\* ---- values ------------------------------------------------------------------------
Val(t, p) == [t |-> t, p |-> p]
XV == Val("x", <<>>)
YV == Val("y", <<>>)
Garbage == Val("g", <<>>)
NV(p) == Val("v", p)                  \* the value of the node at path p

\* ---- trees -------------------------------------------------------------------------
\* X: a mention of x; K: an immediate; Y: the other local. mem: `a[i]`, `f` = its
\* index reads the home in place (only for an X index). conv: a no-op conversion.
Nd(k, ch, f) == [k |-> k, ch |-> ch, f |-> f]
Lf(k) == Nd(k, <<>>, FALSE)
RECURSIVE XCount(_)
XCount(n) == (IF n.k = "X" THEN 1 ELSE 0) +
             (IF Len(n.ch) > 0 THEN XCount(n.ch[1]) ELSE 0) +
             (IF Len(n.ch) > 1 THEN XCount(n.ch[2]) ELSE 0)
Un(c) == {Nd("call", <<c>>, FALSE), Nd("conv", <<c>>, FALSE), Nd("mem", <<c>>, FALSE)} \cup
         (IF c.k = "X" THEN {Nd("mem", <<c>>, TRUE)} ELSE {})
Bi(L, R) == {Nd(k, <<l, r>>, FALSE) : k \in {"bin", "shift", "div"}, l \in L, r \in R}
Ok(S) == {n \in S : XCount(n) <= 2}
T1 == {Lf("X"), Lf("K"), Lf("Y")}
T2 == Ok(UNION {Un(c) : c \in T1})
T3 == Ok((UNION {Un(c) : c \in T2}) \cup Bi(T1, T1))
T4 == IF MaxNodes < 4 THEN {} ELSE Ok((UNION {Un(c) : c \in T3}) \cup Bi(T1, T2) \cup Bi(T2, T1))
T5 == IF MaxNodes < 5 THEN {} ELSE Ok((UNION {Un(c) : c \in T4}) \cup Bi(T1, T3) \cup Bi(T2, T2) \cup Bi(T3, T1))
T6 == IF MaxNodes < 6 THEN {} ELSE Ok((UNION {Un(c) : c \in T5}) \cup Bi(T1, T4) \cup Bi(T2, T3) \cup Bi(T3, T2) \cup Bi(T4, T1))
T7 == IF MaxNodes < 7 THEN {} ELSE Ok((UNION {Un(c) : c \in T6}) \cup Bi(T1, T5) \cup Bi(T2, T4) \cup Bi(T3, T3) \cup
         Bi(T4, T2) \cup Bi(T5, T1))
Level(i) == CASE i = 1 -> T1 [] i = 2 -> T2 [] i = 3 -> T3 [] i = 4 -> T4
                [] i = 5 -> T5 [] i = 6 -> T6 [] i = 7 -> T7
Trees == {t \in UNION {Level(i) : i \in 1..MaxNodes} : XCount(t) >= 1}

RECURSIVE Node(_, _), NPaths(_), PreLess(_, _)
Node(t, p) == IF p = <<>> THEN t ELSE Node(t.ch[Head(p)], Tail(p))
NPaths(n) == {<<>>} \cup UNION {{<<i>> \o q : q \in NPaths(n.ch[i])} : i \in 1..Len(n.ch)}
PreLess(a, b) ==                      \* a comes before b in preorder (textual order)
    IF a = <<>> THEN b # <<>>
    ELSE IF b = <<>> THEN FALSE
    ELSE IF Head(a) = Head(b) THEN PreLess(Tail(a), Tail(b)) ELSE Head(a) < Head(b)
Under(p, q) == Len(q) >= Len(p) /\ SubSeq(q, 1, Len(p)) = p
IsLeaf(n) == n.k \in {"X", "K", "Y", "mem"}
IsVarShift(t, p) == Node(t, p).k = "shift" /\ Node(t, p \o <<2>>).k # "K"
Mentions(t) == {p \in NPaths(t) : Node(t, p).k = "X"}
Other(t, p) == IF \E q \in Mentions(t) : q # p THEN CHOOSE q \in Mentions(t) : q # p ELSE NoPath

\* What a subtree does to fixed registers by ISA fiat (`fixedRegsClobberedBy`).
FixedClob(t, q) ==
    UNION {CASE Node(t, s).k = "div" -> {"d", "ax"}
             [] IsVarShift(t, s)     -> {"c"}
             [] OTHER                -> {} : s \in {s2 \in NPaths(t) : Under(q, s2)}}

\* ---- the analyser's facts and the plan ------------------------------------------------
StmtClobbers(t) ==
    {k \in {"call", "div"} : \E p \in NPaths(t) : Node(t, p).k = k} \cup
    (IF \E p \in NPaths(t) : IsVarShift(t, p) THEN {"shift"} ELSE {})
\* MODEL: planDonations.
Accept(h, u) ==
    IF h = "cs" THEN TRUE
    ELSE IF "call" \in u /\ Bug # "callOk" THEN FALSE
    ELSE IF h = "a" THEN TRUE
    ELSE IF h = "d" THEN "div" \notin u \/ Bug = "divOk"
    ELSE "shift" \notin u \/ Bug = "shiftOk"
\* The homes the analyser hands out (`AllRegs` is positional: no call between the
\* declaration and the last use; `DivRegOk`/`ShiftRegOk` are statement-aware: no
\* div / variable shift in the statement of the last use).
AnalyserHome(t, h) ==
    LET lastX == CHOOSE m \in Mentions(t) : \A q \in Mentions(t) : q = m \/ PreLess(q, m)
        allRegs == ~\E p \in NPaths(t) : Node(t, p).k = "call" /\ PreLess(p, lastX)
    IN CASE h = "cs" -> TRUE
         [] h = "a"  -> allRegs
         [] h = "d"  -> allRegs /\ "div" \notin StmtClobbers(t)
         [] h = "c"  -> allRegs /\ "shift" \notin StmtClobbers(t)

\* ---- locations and the machine --------------------------------------------------------
Loc(k, r, v, tmp) == [k |-> k, r |-> r, v |-> v, tmp |-> tmp]
Imm == Loc("imm", "none", Garbage, FALSE)
YLoc == Loc("reg", "y", YV, FALSE)
HomeLoc(C) == Loc("reg", C.h, XV, FALSE)
TmpLoc(r, v) == Loc("reg", r, v, TRUE)
LocVal(l, q) == IF l.k = "mem" THEN NV(q) ELSE l.v    \* what `place` moves

Rd(E, l) ==
    IF l.r # "none" /\ E.regs[l.r] # l.v
    THEN [E EXCEPT !.bad = TRUE, !.trace = Append(@, <<"READ-STALE", l.r>>)]
    ELSE E
Wr(E, r, v) == [E EXCEPT !.regs[r] = v, !.trace = Append(@, <<"wr", r, v.t, v.p>>)]
Clob(E, S, why) ==
    [E EXCEPT !.regs = [x \in Regs |-> IF x \in S THEN Garbage ELSE E.regs[x]],
              !.trace = Append(@, <<why>>)]
Free(E, l) == IF l.tmp THEN [E EXCEPT !.busy = @ \ {l.r}] ELSE E
Stuck(E, why) == [E EXCEPT !.stuck = TRUE, !.trace = Append(@, <<"STUCK", why>>)]
TakeTmp(E) ==
    LET fr == {i \in 1..Len(PoolSeq) : PoolSeq[i] \notin E.busy}
    IN IF fr = {} THEN [r |-> "t1", e |-> Stuck(E, "pool dry")]
       ELSE LET r == PoolSeq[CHOOSE i \in fr : \A j \in fr : i <= j]
            IN [r |-> r, e |-> [E EXCEPT !.busy = @ \cup {r}]]

\* `markDonateDone`: the mentions under p are read once p's value is computed.
Mark(C, p, E, l) ==
    IF l.tmp \/ l.k = "imm" \/ Bug = "markAny"
    THEN [E EXCEPT !.done = @ \cup {q \in C.ms : Under(p, q)}]
    ELSE E

\* MODEL: takeDying.
TakeDying(C, p, E) ==
    IF /\ p \in C.don
       /\ Other(C.t, p) = NoPath \/ Other(C.t, p) \in E.done \/ Bug = "noWait"
       /\ C.h \notin E.busy
       /\ ~E.xdon
    THEN [loc |-> TmpLoc(C.h, XV),
          e |-> [E EXCEPT !.busy = @ \cup {C.h}, !.xdon = TRUE, !.donated = @ \cup {p},
                          !.trace = Append(@, <<"donate", p>>)]]
    ELSE [loc |-> HomeLoc(C), e |-> E]

\* ---- the emitter ------------------------------------------------------------------------
\* EV: `emitValue` with a dont-care destination; [loc, e].
\* Into: `emitValue` into a pinned register; [v, e].
\* Leaf: `leafLoc`; Idx: the index of a memory leaf.
RECURSIVE EV(_, _, _), EVTag(_, _, _), Into(_, _, _, _), Leaf(_, _, _, _), Idx(_, _, _),
          Bin(_, _, _), Div(_, _, _)
EV(C, p, E) ==
    LET n == Node(C.t, p)
    IN CASE n.k = "K" -> [loc |-> Imm, e |-> E]
         [] n.k = "Y" -> [loc |-> YLoc, e |-> E]
         [] n.k = "X" -> TakeDying(C, p, E)
         [] OTHER -> LET r == EVTag(C, p, E) IN [loc |-> r.loc, e |-> Mark(C, p, r.e, r.loc)]

EVTag(C, p, E) ==
    LET n == Node(C.t, p)
    IN CASE n.k = "conv" -> EV(C, p \o <<1>>, E)
         [] n.k = "mem" ->
              LET i  == Idx(C, p, E)
                  e1 == Free(Rd(i.e, i.loc), i.loc)
                  tk == TakeTmp(e1)
              IN [loc |-> TmpLoc(tk.r, NV(p)), e |-> Wr(tk.e, tk.r, NV(p))]
         [] n.k = "call" ->
              LET a  == EV(C, p \o <<1>>, E)
                  e1 == Free(Wr(Rd(a.e, a.loc), "a", LocVal(a.loc, p \o <<1>>)), a.loc)
                  e2 == Clob(e1, CallClob, "call")
                  tk == TakeTmp(e2)
              IN [loc |-> TmpLoc(tk.r, NV(p)), e |-> Wr(tk.e, tk.r, NV(p))]
         [] n.k = "div" -> Div(C, p, E)
         [] OTHER -> Bin(C, p, E)

Into(C, q, reg, E) ==
    LET n == Node(C.t, q)
    IN CASE n.k = "X" -> [v |-> XV, e |-> Wr(Rd(E, HomeLoc(C)), reg, XV)]
         [] n.k = "Y" -> [v |-> YV, e |-> Wr(Rd(E, YLoc), reg, YV)]
         [] n.k = "K" -> [v |-> NV(q), e |-> Wr(E, reg, NV(q))]
         [] OTHER ->
              LET r == EV(C, q, E)
              IN [v |-> LocVal(r.loc, q),
                  e |-> Free(Wr(Rd(r.e, r.loc), reg, LocVal(r.loc, q)), r.loc)]

Idx(C, p, E) ==
    IF Node(C.t, p).f THEN [loc |-> HomeLoc(C), e |-> E]
    ELSE EV(C, p \o <<1>>, E)

Leaf(C, q, deferOk, E) ==
    IF Node(C.t, q).k = "mem" /\ deferOk
    THEN LET i == Idx(C, q, E) IN [loc |-> Loc("mem", i.loc.r, i.loc.v, i.loc.tmp), e |-> i.e]
    ELSE EV(C, q, E)

\* MODEL: emitBin.
Bin(C, p, E) ==
    LET lq == p \o <<1>>
        rq == p \o <<2>>
        shift == Node(C.t, p).k = "shift"
        varShift == IsVarShift(C.t, p)
        lhsLeaf == IsLeaf(Node(C.t, lq))
        rhsLeaf == IsLeaf(Node(C.t, rq))
    IN
    IF lhsLeaf /\ ~rhsLeaf /\ ~shift THEN
        \* leaf op computed: the rhs accumulates, the leaf lhs folds after
        LET a  == TakeTmp(E)
            r  == EV(C, rq, a.e)
            rv == LocVal(r.loc, rq)
            e1 == Free(Wr(Rd(r.e, r.loc), a.r, rv), r.loc)
            l  == Leaf(C, lq, TRUE, e1)
            e2 == Wr(Rd(Rd(l.e, l.loc), TmpLoc(a.r, rv)), a.r, NV(p))
        IN [loc |-> TmpLoc(a.r, NV(p)), e |-> Free(e2, l.loc)]
    ELSE
        LET lhsReadsC == C.h = "c" /\ \E m \in C.ms : Under(lq, m)
            deferOk == ~(varShift /\ ("c" \in FixedClob(C.t, lq) \/ lhsReadsC))
            l0 == IF lhsLeaf THEN Leaf(C, lq, deferOk, E) ELSE EV(C, lq, E)
            evac == l0.loc.k = "reg" /\ l0.loc.r \in FixedClob(C.t, rq)
            l1 == IF evac
                  THEN LET tk == TakeTmp(l0.e)
                       IN [loc |-> TmpLoc(tk.r, l0.loc.v),
                           e |-> Free(Wr(Rd(tk.e, l0.loc), tk.r, l0.loc.v), l0.loc)]
                  ELSE l0
            r1 == IF varShift THEN
                    IF "c" \in l1.e.busy
                    THEN [loc |-> Imm, e |-> Stuck(l1.e, "shift count register holds a temp")]
                    ELSE LET c == Into(C, rq, "c", l1.e)
                         IN [loc |-> Loc("reg", "c", c.v, FALSE), e |-> c.e]
                  ELSE IF rhsLeaf THEN Leaf(C, rq, TRUE, l1.e)
                  ELSE EV(C, rq, l1.e)
            L == l1.loc
            R == r1.loc
            reuseL == L.k = "reg" /\ L.tmp
            aliasR == ~reuseL /\ R.k = "reg" /\ R.tmp /\ ~shift
            tk == IF reuseL THEN [r |-> L.r, e |-> r1.e]
                  ELSE IF aliasR THEN [r |-> R.r, e |-> r1.e]
                  ELSE TakeTmp(r1.e)
            e1 == IF aliasR THEN Wr(Rd(Rd(tk.e, L), R), tk.r, NV(p))
                  ELSE Wr(Rd(Wr(Rd(tk.e, L), tk.r, LocVal(L, lq)), R), tk.r, NV(p))
            e2 == IF aliasR THEN e1 ELSE Free(e1, R)
            e3 == IF reuseL THEN e2 ELSE Free(e2, L)
        IN [loc |-> TmpLoc(tk.r, NV(p)), e |-> e3]

\* MODEL: emitDivMod.
Div(C, p, E) ==
    IF "d" \in E.busy THEN [loc |-> Imm, e |-> Stuck(E, "div while rdx holds a temp")]
    ELSE
    LET d  == EV(C, p \o <<2>>, E)
        dv == d.loc
    IN IF dv.k = "reg" /\ dv.r \in {"ax", "d"}
       THEN [loc |-> Imm, e |-> Stuck(d.e, "divisor in rax/rdx")]
       ELSE
       LET a  == Into(C, p \o <<1>>, "ax", d.e)
           e1 == Clob(a.e, {"d"}, "cqo")
           e2 == Wr(Rd(e1, dv), "ax", NV(p))
           e3 == Free(Clob(e2, {"d"}, "idiv"), dv)
           tk == TakeTmp(e3)
       IN [loc |-> TmpLoc(tk.r, NV(p)), e |-> Wr(tk.e, tk.r, NV(p))]

\* A statement `y = e`: the consumer reads the root's value.
Run(t, h, donate) ==
    LET ms == Mentions(t)
        C  == [t |-> t, h |-> h, ms |-> ms,
               don |-> IF donate /\ Accept(h, StmtClobbers(t)) THEN ms ELSE {}]
        E0 == [regs |-> [r \in Regs |-> IF r = h THEN XV ELSE IF r = "y" THEN YV ELSE Garbage],
               busy |-> {}, done |-> {}, xdon |-> FALSE, donated |-> {},
               bad |-> FALSE, stuck |-> FALSE, trace |-> <<>>]
        r  == EV(C, <<>>, E0)
    IN Free(Rd(r.e, r.loc), r.loc)

VARIABLES tree, home, base, res
vars == <<tree, home, base, res>>

Init ==
    /\ tree \in Trees
    /\ home \in Homes
    /\ base = Run(tree, home, FALSE)
    /\ res = Run(tree, home, TRUE)
Next == UNCHANGED vars
Spec == Init /\ [][Next]_vars

\* ---- properties --------------------------------------------------------------------------
Pre == (HomeRule = "baseline" \/ AnalyserHome(tree, home)) /\ ~base.bad /\ ~base.stuck
ReadsIntact == Pre => ~res.bad
NotStuck    == Pre => ~res.stuck

\* Information: the analyser's homes compile correctly without donation.
AnalyserSound == AnalyserHome(tree, home) => ~base.bad /\ ~base.stuck

\* Probes, expected to FAIL (the paths are reached).
NoDonation      == Pre => res.donated = {}
NoPairDonation  == Pre => \A p \in res.donated : Other(tree, p) = NoPath
NoVolatileDonor == Pre => (res.donated # {} => home = "cs")
NoInPlace       == Pre => ~\E i \in 1..Len(res.trace) :
                           res.trace[i][1] = "wr" /\ res.trace[i][2] = home /\ res.donated # {}
====
