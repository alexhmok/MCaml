import Std.Tactic.BVDecide
import Mcf.Sem
import Mcf.Parse
import Mcf.SymExec

/-
  What "equivalent" means, and the stage-1 proof tactic.

  Observable slots: every slot either program mentions EXCEPT the scratch
  set below, which MCaml's runtime conventions make dead at function exit
  (see CLAUDE.md "Runtime conventions"). Everything else — `$ret`,
  `$ref_*`, `$tick_iters_*`, `param_N`, globals — must end equal.
  `param_N` is deliberately observable (conservative: a caller may in
  principle read its own params after a zero-argument call).

  Precondition: runtime constant slots hold their values (`$c256` = 256).
-/
namespace Mcf

def isScratch (n : String) : Bool :=
  (n.startsWith "$r" && n.length > 2 && ((n.drop 2).all Char.isDigit)) ||
  n == "$arr_result" || n == "$arr_set_val" || n == "$fmul_t" ||
  n == "$code" || n.startsWith "$apply_arg_"

def obsSlots (names : Array String) : List Nat :=
  (List.range names.size).filter fun i => !isScratch names[i]!

def constSlots (names : Array String) : List (Nat × Val) :=
  (List.range names.size).filterMap fun i =>
    if names[i]! == "$c256" then some (i, 256) else none

/-- The per-pair statement `mc_equiv` proves (`n` = slot-table size). -/
def EquivSpec (n : Nat) (ref cand : List Cmd) (obs : List Nat)
    (consts : List (Nat × Val)) : Prop :=
  ∀ sc : Nat → Val, (∀ p ∈ consts, sc p.1 = p.2) →
    (∀ k ∈ obs, (run n ref sc).get k = (run n cand sc).get k) ∧
    (run n ref sc).out = (run n cand sc).out

/-- The end-to-end claim about the actual file texts. -/
def Verified (refFiles candFiles : List (String × String)) (f : String) : Prop :=
  ∃ ref cand names obs consts,
    Parse.resolvePair refFiles candFiles f = .ok (ref, cand, names) ∧
    obs = obsSlots names ∧ consts = constSlots names ∧
    EquivSpec names.size ref cand obs consts

/-- Stage-1 tactic: symbolically execute both programs with a CONTROLLED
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
        intro sc hpre
        simp only [$ls,*, run, initSlots, St.get, Nat.reduceAdd,
          List.forall_mem_cons, List.forall_mem_nil, List.mem_cons, List.mem_nil_iff,
          or_false, forall_eq_or_imp, forall_eq, and_true, true_and, implies_true] at hpre ⊢
        all_goals mc_symexec
        all_goals (try simp only [getAt, List.cons.injEq, Prod.mk.injEq, and_true, true_and] at *)
        all_goals bv_decide (config := { timeout := $t })))

end Mcf
