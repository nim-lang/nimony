/-
  Prelude of the Lean backend (`src/leanback`). `leanback` copies it in front
  of every module it emits, so a generated file needs nothing but core Lean.

  A Nim `seq[int]` is a `Nimony.Seq`, read and written through `get`/`set`/
  `len` only. Out-of-range indices are harmless (`get` gives 0, `set` does
  nothing), so the `get`/`set` lemmas are unconditional and `grind` can use
  them without first proving a bound.

  Spec predicates (`SortedRange`, ...) stay folded in hypotheses: `grind`
  normalizes a local `∀` into arithmetic before picking a trigger, which loses
  the `get` terms. Each one has an `elim` lemma with an explicit
  `grind_pattern` instead, and `nimony_vc` unfolds them only in the goal.
-/
namespace Nimony

abbrev Seq := Array Int

def len (s : Seq) : Int := s.size
def get (s : Seq) (i : Int) : Int := if 0 ≤ i then s[i.toNat]! else 0
def set (s : Seq) (i v : Int) : Seq := if 0 ≤ i then s.set! i.toNat v else s

/-- `system.MaxContainerLen`: no container is longer. -/
def maxLen : Int := 4611686018427387903

theorem len_nonneg (s : Seq) : 0 ≤ len s := by simp [len]
theorem len_set (s : Seq) (i v : Int) : len (set s i v) = len s := by
  unfold len set; split <;> simp
theorem get_set (s : Seq) (i j v : Int) :
    get (set s i v) j = if i = j ∧ 0 ≤ i ∧ i < len s then v else get s j := by
  unfold get set len
  split <;> split <;> grind

attribute [grind =] len_set get_set
attribute [grind .] len_nonneg

def SortedRange (s : Seq) (lo hi : Int) : Prop :=
  ∀ a b, lo ≤ a → a < b → b < hi → get s a ≤ get s b
def LeRanges (s : Seq) (lo1 hi1 lo2 hi2 : Int) : Prop :=
  ∀ a b, lo1 ≤ a → a < hi1 → lo2 ≤ b → b < hi2 → get s a ≤ get s b
def Perm (a b : Seq) : Prop := a.toList.Perm b.toList

theorem SortedRange.elim {s : Seq} {lo hi a b : Int} (h : SortedRange s lo hi)
    (h1 : lo ≤ a) (h2 : a < b) (h3 : b < hi) : get s a ≤ get s b := h a b h1 h2 h3
grind_pattern SortedRange.elim => SortedRange s lo hi, get s a, get s b

theorem LeRanges.elim {s : Seq} {lo1 hi1 lo2 hi2 a b : Int} (h : LeRanges s lo1 hi1 lo2 hi2)
    (h1 : lo1 ≤ a) (h2 : a < hi1) (h3 : lo2 ≤ b) (h4 : b < hi2) : get s a ≤ get s b :=
  h a b h1 h2 h3 h4
grind_pattern LeRanges.elim => LeRanges s lo1 hi1 lo2 hi2, get s a, get s b

theorem Perm.refl' (s : Seq) : Perm s s := List.Perm.refl _
attribute [grind .] Perm.refl'

/-- A swap of two in-range elements, written as the two stores a swap through
a temporary produces, permutes the sequence. -/
theorem Perm.swap {s t : Seq} {i j : Int} (h : Perm s t)
    (hi0 : 0 ≤ i) (hi1 : i < len s) (hj0 : 0 ≤ j) (hj1 : j < len s) :
    Perm (set (set s i (get s j)) j (get s i)) t := by
  unfold Perm at *
  refine List.Perm.trans ?_ h
  unfold len at hi1 hj1
  have hi : i.toNat < s.size := by omega
  have hj : j.toNat < s.size := by omega
  have e : (set (set s i (get s j)) j (get s i)).toList =
      (s.toList.set i.toNat s.toList[j.toNat]).set j.toNat s.toList[i.toNat] := by
    simp [set, get, hi0, hj0, Array.set!, getElem!_pos, hi, hj]
  rw [e]
  exact List.set_set_perm (by simpa using hi) (by simpa using hj)
grind_pattern Perm.swap => Perm (set (set s i (get s j)) j (get s i)) t

/-- `s` with the elements at `i` and `j` exchanged: the two stores a swap
through a temporary produces. -/
def swapped (s : Seq) (i j : Int) : Seq := set (set s i (get s j)) j (get s i)
theorem swapped_eq (s : Seq) (i j : Int) :
    swapped s i j = set (set s i (get s j)) j (get s i) := rfl
attribute [grind =] swapped_eq

/-- Discharges one verification condition: split the conjunction, unfold the
spec predicates in the goal only (hypotheses stay folded and are used through
their `elim` lemmas), then `grind`. -/
macro "nimony_vc" : tactic => `(tactic| (
  intros
  repeat' apply And.intro
  all_goals (
    try unfold SortedRange
    try unfold LeRanges
    intros
    grind)))

end Nimony
