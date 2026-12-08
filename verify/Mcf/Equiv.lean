import Std.Tactic.BVDecide
import Mcf.Sem
import Mcf.Parse
import Mcf.SymExec

/-
  What "equivalent" means, and the proof tactic.

  Observable slots: every slot either program mentions EXCEPT the scratch
  set below, which MCaml's runtime conventions make dead at function exit
  (see CLAUDE.md "Runtime conventions"). Everything else — `$ret`,
  `$ref_*`, `$tick_iters_*`, `param_N`, globals — must end equal.
  `param_N` is deliberately observable (conservative: a caller may in
  principle read its own params after a zero-argument call).
  Scratch: `$r<N>`, `$arr_result`, `$arr_set_val`, `$fmul_t`, `$code`,
  `$apply_arg_*`, the hidden macro-argument slots `$macro*`, and the
  macro-argument record `mcaml:tmp args` (`@mcaml:tmp/…`), which MCaml
  writes right before every macro call.

  Observable storage: every storage list either program mentions; two lists
  are equal iff they have the same length and every element agrees (same
  kind; an int's value; a compound's mentioned fields and the identity of
  its unmentioned ones, see `Mcf.Sem` field 1).

  Preconditions: runtime constant slots hold their values (`$c256` = 256);
  list lengths are non-negative ints.
-/
namespace Mcf

def isScratch (n : String) : Bool :=
  (n.startsWith "$r" && n.length > 2 && ((n.drop 2).all Char.isDigit)) ||
  n == "$arr_result" || n == "$arr_set_val" || n == "$fmul_t" ||
  n == "$code" || n.startsWith "$apply_arg_" || n.startsWith "$macro" ||
  n.startsWith "@mcaml:tmp/"

def obsSlots (names : Array String) : List Nat :=
  (List.range names.size).filter fun i => !isScratch names[i]!

def constSlots (names : Array String) : List (Nat × Val) :=
  (List.range names.size).filterMap fun i =>
    if names[i]! == "$c256" then some (i, 256) else none

/-- Field ids of the named compound fields (`Mcf.Sem`: ids ≥ 2). -/
def fieldIds (t : Parse.Tab) : List Nat := (List.range t.fieldNames.size).map (· + 2)

/-- The per-pair statement `mc_equiv` proves (`n` = number of slots, `nl` =
    number of storage lists). The element index `j` is universally
    quantified, so the storage part says "every in-range element agrees". -/
def EquivSpec (n nl : Nat) (ref cand : Cmds) (obs : List Nat)
    (consts : List (Nat × Val)) (roots flds : List Nat) : Prop :=
  ∀ (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool) (iv : Nat → Val → Nat → Val)
    (j : Val),
    (∀ p ∈ consts, sc p.1 = p.2) → (∀ r ∈ roots, (0 : Val).sle (len0 r) = true) →
    (∀ k ∈ obs, (run n nl ref ⟨sc, len0, ih, iv⟩).get k =
                (run n nl cand ⟨sc, len0, ih, iv⟩).get k) ∧
    (run n nl ref ⟨sc, len0, ih, iv⟩).out = (run n nl cand ⟨sc, len0, ih, iv⟩).out ∧
    (∀ r ∈ roots,
      ((run n nl ref ⟨sc, len0, ih, iv⟩).list r).len =
        ((run n nl cand ⟨sc, len0, ih, iv⟩).list r).len ∧
      (inRange j ((run n nl ref ⟨sc, len0, ih, iv⟩).list r).len = true →
        cellEq ((run n nl ref ⟨sc, len0, ih, iv⟩).list r)
               ((run n nl cand ⟨sc, len0, ih, iv⟩).list r) flds j = true))

/-- The end-to-end claim about the actual file texts. -/
def Verified (refFiles candFiles : List (String × String)) (f : String) : Prop :=
  ∃ (ref cand : Cmds) (t : Parse.Tab) (obs : List Nat) (consts : List (Nat × Val)) (roots flds : List Nat),
    Parse.resolvePair refFiles candFiles f = .ok (ref, cand, t) ∧
    obs = obsSlots t.slots ∧ consts = constSlots t.slots ∧
    roots = List.range t.roots.size ∧ flds = fieldIds t ∧
    EquivSpec t.slots.size t.roots.size ref cand obs consts roots flds

/-- The proof tactic: symbolically execute both programs with a CONTROLLED
    `simp only` set (the full simp set wanders: e.g. it evaluated
    `BitVec.ofInt 32 98304` in unary), then discharge the residual
    bit-vector goal with `bv_decide`. The generated proof file marks its
    program/obs/const definitions `@[simp]` and passes them in. A
    `bv_decide` timeout (seconds, default 10) is the optional trailing number. -/
syntax "mc_equiv" "[" Lean.Parser.Tactic.simpLemma,* "]" (num)? : tactic

macro_rules
  | `(tactic| mc_equiv [$ls,*]) => `(tactic| mc_equiv [$ls,*] 10)
  | `(tactic| mc_equiv [$ls,*] $t:num) =>
    `(tactic| (
        unfold EquivSpec
        intro sc len0 ih iv j hpre hlen
        simp only [$ls,*, run, initSlots, initLs, initL, Cmds.ofList, St.get, St.list,
          Nat.reduceAdd,
          List.forall_mem_cons, List.forall_mem_nil, List.mem_cons, List.mem_nil_iff,
          or_false, forall_eq_or_imp, forall_eq, and_true, true_and, implies_true] at hpre hlen ⊢
        all_goals mc_symexec
        all_goals mc_finish
        all_goals bv_decide (config := { timeout := $t })))

end Mcf
