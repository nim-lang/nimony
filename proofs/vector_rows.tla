---- MODULE vector_rows ----
\* TLA+ model of arkham's x86-64 vector rows (`emitVecInstr`, src/arkham/x64/value.nim;
\* grep MODEL: in src/arkham). A vector local lives in a SIMD register or in a stack
\* slot, and every row has to compute the right value from ANY placement of its
\* operands, inside a fixed budget of scratch registers.
\*
\* A configuration is a row plus where each operand lives: in the row's destination
\* register "d" (the destination is that local), in a register of its own, or in a
\* slot. Two operands may be the same local. The row is lowered to a list of
\* instructions, transcribed from the emitter, and the list is executed on concrete
\* lanes. A register holds 2*L lanes; a 128-bit instruction reads the low L.
\*
\*   Correct        the destination ends up with the row's value
\*   OperandsIntact no operand other than the destination changed
\*   TempBudget     at most VecTemps scratch registers beside the destination.
\*                  This is the number the planner's `VectorScratchReserve` relies on:
\*                  that many pool registers, less the reserved bridge, plus one for
\*                  a destination that is itself a scratch, never home a local.
\*
\* Bug injection (`Bug`, proofs/run_vector_rows_tlc.sh):
\*   "clobberB"  copy A into the destination although it holds B       -> Correct
\*   "avxDest"   the same for the three-address rows' spilled A         -> Correct
\*   "foldAlias" fold the high half in place when the source IS the
\*               destination                                            -> Correct
\*   "lowMove"   set a 256-bit source aside with a 128-bit move         -> Correct

EXTENDS Integers, Sequences, FiniteSets

CONSTANTS Bug, VecTemps
ASSUME Bug \in {"none", "clobberB", "avxDest", "foldAlias", "lowMove"}

Rows == {"add", "sub", "mul", "fma", "sum",          \* 128 bit
         "addy", "suby", "muly", "fmay", "sumy"}     \* 256 bit
Wide(r) == r \in {"addy", "suby", "muly", "fmay", "sumy"}
Temps == {"t1", "t2", "t3"}
Regs  == {"d", "ra", "rb"} \cup Temps
Slots == {"sa", "sb", "sc"}
Cells == Regs \cup Slots

VARIABLES row, L, pa, pb, pc, mem, code, start
vars == <<row, L, pa, pb, pc, mem, code, start>>

IsReg(p) == p \in Regs
I(op, d, s) == <<op, d, s>>

\* ---- the lowerings: sequences of <<op, destination, source>> ---------------------
\* `Into(d, p)`: `vecInto`, nothing when the value is there already.
Into(op, d, p) == IF p = d THEN <<>> ELSE <<I(op, d, p)>>
\* `vecReg`: the operand's own register, or the scratch `t` it is loaded into.
RegOf(p, t)       == IF IsReg(p) THEN p ELSE t
LoadOf(op, p, t)  == IF IsReg(p) THEN <<>> ELSE <<I(op, t, p)>>

Bin128(op, a, b) ==
  IF b # "d" \/ a = "d" \/ Bug = "clobberB"
  THEN Into("mov", "d", a) \o LoadOf("mov", b, "t1") \o <<I(op, "d", RegOf(b, "t1"))>>
  ELSE IF op # "subp"
  THEN LoadOf("mov", a, "t1") \o <<I(op, "d", RegOf(a, "t1"))>>
  ELSE <<I("mov", "t1", a), I(op, "t1", "d"), I("mov", "d", "t1")>>

Fma128(c, a, b) ==
  Into("mov", "t1", a) \o LoadOf("mov", b, "t2") \o <<I("mulp", "t1", RegOf(b, "t2"))>>
    \o Into("mov", "d", c) \o <<I("addp", "d", "t1")>>

\* Three-address rows: the source field is the pair <<A, B>>.
Bin256(op, a, b) ==
  LET direct == ~IsReg(a) /\ (b # "d" \/ Bug = "avxDest")
      ra     == IF direct THEN "d" ELSE RegOf(a, "t1")
  IN  (IF direct THEN <<I("movy", "d", a)>> ELSE LoadOf("movy", a, "t1"))
        \o LoadOf("movy", b, "t2") \o <<I(op, "d", <<ra, RegOf(b, "t2")>>)>>

Fma256(c, a, b) ==
  Into("movy", "d", c) \o LoadOf("movy", a, "t1") \o LoadOf("movy", b, "t2")
    \o <<I("fmay", "d", <<RegOf(a, "t1"), RegOf(b, "t2")>>)>>

\* `vecHsum128(dest = d, src)`. With two lanes (f64) the packed add stands for the
\* scalar one: only lane 1 is the result.
Hsum(src) ==
  (IF src # "d" \/ Bug = "foldAlias"
   THEN Into("mov", "d", src) \o <<I("shufHi", "d", "d"), I("addp", "d", src)>>
   ELSE <<I("mov", "t1", "d"), I("shufHi", "t1", "t1"), I("addp", "d", "t1")>>)
  \o (IF L = 4 THEN <<I("mov", "t1", "d"), I("shuf1", "t1", "t1"), I("adds", "d", "t1")>>
      ELSE <<>>)

Sum128(a) == IF IsReg(a) THEN Hsum(a) ELSE <<I("mov", "d", a)>> \o Hsum("d")

Sum256(a) ==
  LET load == IF IsReg(a) THEN <<>> ELSE <<I("movy", "d", a)>>
      src  == IF IsReg(a) THEN a ELSE "d"
      fold == IF Bug = "lowMove" /\ src = "d"
              THEN <<I("mov", "t2", "d"), I("extHi", "t1", "t2"), I("addp", "d", "t1")>>
              ELSE IF src = "d"
              THEN <<I("extHi", "t1", "d"), I("addp", "d", "t1")>>
              ELSE <<I("extHi", "d", src), I("addp", "d", src)>>
  IN  load \o fold \o Hsum("d")

Lower ==
  CASE row = "add"  -> Bin128("addp", pa, pb)
    [] row = "sub"  -> Bin128("subp", pa, pb)
    [] row = "mul"  -> Bin128("mulp", pa, pb)
    [] row = "fma"  -> Fma128(pc, pa, pb)
    [] row = "sum"  -> Sum128(pa)
    [] row = "addy" -> Bin256("addy", pa, pb)
    [] row = "suby" -> Bin256("suby", pa, pb)
    [] row = "muly" -> Bin256("muly", pa, pb)
    [] row = "fmay" -> Fma256(pc, pa, pb)
    [] OTHER        -> Sum256(pa)

\* ---- the machine -----------------------------------------------------------------
Lanes == 1..(2*L)
Low(f(_), old) == [i \in Lanes |-> IF i <= L THEN f(i) ELSE old[i]]

Exec(in, m) ==
  LET d == in[2]  s == in[3]  D == m[d]
      mv(i)  == m[s][i]
      hi(i)  == m[s][(L \div 2) + 1 + ((i - 1) % (L \div 2))]
      l1(i)  == m[s][2]
      ex(i)  == m[s][L + i]
      ad(i)  == D[i] + m[s][i]
      sb(i)  == D[i] - m[s][i]
      ml(i)  == D[i] * m[s][i]
      ss(i)  == IF i = 1 THEN D[1] + m[s][1] ELSE D[i]
      v == CASE in[1] = "mov"    -> Low(mv, [i \in Lanes |-> 0])
             [] in[1] = "movy"   -> m[s]
             [] in[1] = "shufHi" -> Low(hi, D)
             [] in[1] = "shuf1"  -> Low(l1, D)
             [] in[1] = "extHi"  -> Low(ex, [i \in Lanes |-> 0])
             [] in[1] = "addp"   -> Low(ad, D)
             [] in[1] = "subp"   -> Low(sb, D)
             [] in[1] = "mulp"   -> Low(ml, D)
             [] in[1] = "adds"   -> Low(ss, D)
             [] in[1] = "addy"   -> [i \in Lanes |-> m[s[1]][i] + m[s[2]][i]]
             [] in[1] = "suby"   -> [i \in Lanes |-> m[s[1]][i] - m[s[2]][i]]
             [] in[1] = "muly"   -> [i \in Lanes |-> m[s[1]][i] * m[s[2]][i]]
             [] OTHER            -> [i \in Lanes |-> D[i] + m[s[1]][i] * m[s[2]][i]]
  IN  [m EXCEPT ![d] = v]

\* Every cell starts with lanes of its own, so a read of the wrong cell or of the
\* wrong lane shows up in the result.
Base(c) == CASE c = "d" -> 100 [] c = "ra" -> 211 [] c = "rb" -> 331 [] c = "sa" -> 457
             [] c = "sb" -> 587 [] c = "sc" -> 701 [] c = "t1" -> 823 [] c = "t2" -> 941
             [] OTHER -> 1069

NeedsB(r) == r \notin {"sum", "sumy"}
NeedsC(r) == r \in {"fma", "fmay"}

Init ==
  /\ row \in Rows /\ L \in {2, 4}
  /\ pa \in {"d", "ra", "sa"}
  \* "ra"/"sa" again: B is the same local as A. Only one local lives in "d".
  /\ pb \in IF NeedsB(row) THEN {"d", "ra", "rb", "sa", "sb"} ELSE {"rb"}
  /\ (pb = "ra" => pa = "ra") /\ (pb = "sa" => pa = "sa")
  \* The accumulator lives in "d", or in a slot, and then "d" is a scratch that
  \* homes nothing (`vecAccum`).
  /\ pc \in IF NeedsC(row) THEN {"d", "sa", "sb", "sc"} ELSE {"d"}
  /\ (pc = "sa" => pa = "sa") /\ (pc = "sb" => pb = "sb")
  /\ (NeedsC(row) /\ pc # "d" => pa # "d" /\ pb # "d")
  /\ mem = [c \in Cells |-> [i \in 1..(2*L) |-> Base(c) + i*i]]
  /\ start = mem
  /\ code = Lower

Next == /\ code # <<>>
        /\ mem' = Exec(Head(code), mem)
        /\ code' = Tail(code)
        /\ UNCHANGED <<row, L, pa, pb, pc, start>>
Spec == Init /\ [][Next]_vars

\* ---- the claims ------------------------------------------------------------------
RECURSIVE SumTo(_, _)
SumTo(v, n) == IF n = 0 THEN 0 ELSE v[n] + SumTo(v, n - 1)

A == start[pa]
B == start[pb]
C == start[pc]
Value(i) ==
  CASE row \in {"add", "addy"} -> A[i] + B[i]
    [] row \in {"sub", "suby"} -> A[i] - B[i]
    [] row \in {"mul", "muly"} -> A[i] * B[i]
    [] row \in {"fma", "fmay"} -> C[i] + A[i] * B[i]
    [] row = "sum"             -> SumTo(A, L)
    [] OTHER                   -> SumTo(A, 2*L)
ResultLanes == IF row \in {"sum", "sumy"} THEN {1} ELSE IF Wide(row) THEN Lanes ELSE 1..L

Correct == code = <<>> => \A i \in ResultLanes : mem["d"][i] = Value(i)
OperandsIntact == \A c \in {"ra", "rb", "sa", "sb", "sc"} : mem[c] = start[c]
TempBudget ==
  Cardinality({t \in Temps : \E k \in 1..Len(code) : code[k][2] = t}) <= VecTemps
\* A probe: some row does use the whole budget.
NeverFull ==
  Cardinality({t \in Temps : \E k \in 1..Len(code) : code[k][2] = t}) < VecTemps
====
