import Std.Tactic.BVDecide
import Mcf.Sem
import Mcf.Parse
import Mcf.SymExec
import Mcf.Scan
import Mcf.Dead

/-
  What "equivalent" means, and the proof tactic.

  Observable slots (`Scan.obsSlots`): every slot either program mentions
  EXCEPT the scratch set (`Scan.isScratch`), which MCaml's runtime
  conventions make dead at function exit
  (see CLAUDE.md "Runtime conventions"). Everything else — `$ret`,
  `$ref_*`, `$tick_iters_*`, `param_N`, globals — must end equal.
  `param_N` is deliberately observable (conservative: a caller may in
  principle read its own params after a zero-argument call).
  Scratch: `$r<N>`, `$arr_result`, `$arr_set_val`, `$fmul_t`, `$code`,
  `$apply_arg_*`, the hidden macro-argument slots `$macro*`, and the
  macro-argument record `mcaml:tmp args` (`@mcaml:tmp/…`), which MCaml
  writes right before every macro call. A function that runs in its
  caller's register frame, and a runtime getter's `$arr_result`, are
  exceptions: see `Scan.obsSlots`. The function's returned value is
  observable (`Mcf.Sem`, "Return values").

  What state equality cannot say (registers the caller may keep live,
  scores that may be unset, storage that may not exist) is a separate
  conjunct of `Verified`: `Scan.violations … = []`.

  Observable storage: every storage list either program mentions; two lists
  are equal iff they have the same length and every element agrees (same
  kind; an int's value; a compound's mentioned fields and the identity of
  its unmentioned ones, see `Mcf.Sem` field 1).

  Preconditions: runtime constant slots hold their values (`$c256` = 256);
  the result slot is 0 (nothing returned yet);
  list lengths are non-negative ints.
-/
namespace Mcf

def constSlots (names : Array String) : List (Nat × Val) :=
  (List.range names.size).filterMap fun i =>
    if names[i]! == "$c256" then some (i, 256)
    else if names[i]! == Parse.retName then some (i, 0)
    else none

/-- Field ids of the named compound fields (`Mcf.Sem`: ids ≥ 2). -/
def fieldIds (t : Parse.Tab) : List Nat := (List.range t.fieldNames.size).map (· + 2)

/-- Observable agreement of `ref` run with oracle `O1` and `cand` run with
    `O2` (`n` = number of slots, `nl` = number of storage lists). The element
    index `j` is universally quantified, so the storage part says "every
    in-range element agrees". -/
def ObsEq (n nl : Nat) (O1 O2 : Oracle) (ref cand : Cmds) (obs : List Nat)
    (consts : List (Nat × Val)) (roots flds : List Nat) : Prop :=
  ∀ (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool) (iv : Nat → Val → Nat → Val)
    (j : Val),
    (∀ p ∈ consts, sc p.1 = p.2) → (∀ r ∈ roots, (0 : Val).sle (len0 r) = true) →
    (∀ k ∈ obs, (run O1 n nl ref ⟨sc, len0, ih, iv⟩).get k =
                (run O2 n nl cand ⟨sc, len0, ih, iv⟩).get k) ∧
    (run O1 n nl ref ⟨sc, len0, ih, iv⟩).out = (run O2 n nl cand ⟨sc, len0, ih, iv⟩).out ∧
    (∀ r ∈ roots,
      ((run O1 n nl ref ⟨sc, len0, ih, iv⟩).list r).len =
        ((run O2 n nl cand ⟨sc, len0, ih, iv⟩).list r).len ∧
      (inRange j ((run O1 n nl ref ⟨sc, len0, ih, iv⟩).list r).len = true →
        cellEq ((run O1 n nl ref ⟨sc, len0, ih, iv⟩).list r)
               ((run O2 n nl cand ⟨sc, len0, ih, iv⟩).list r) flds j = true))

/-- The per-pair statement `mc_equiv` proves: observable agreement when both
    sides' oracle calls are answered by the same, arbitrary oracle, except
    for the slots `D` calls dead (Mcf/Dead.lean). -/
def EquivSpec (n nl : Nat) (D : Dead) (ref cand : Cmds) (obs : List Nat)
    (consts : List (Nat × Val)) (roots flds : List Nat) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk),
    ObsEq n nl (wrap n D O J1) (wrap n D O J2) ref cand obs consts roots flds

/-- One side's bodies of the recursive functions (`true` = reference). -/
def bodyOf (side : Bool) (bodies : List (String × Cmds × Cmds)) (g : String) : Cmds :=
  match bodies.find? (·.1 == g) with
  | some b => if side then b.2.1 else b.2.2
  | none => .nil

/-- The dead slots `ds` gives the functions in `bodies`; none for others. -/
def deadOf (bodies : List (String × Cmds × Cmds)) (ds : List (String × List Nat × List Nat)) : Dead :=
  fun g => if (bodies.find? (·.1 == g)).isSome then
      ((ds.find? (·.1 == g)).map (·.2)).getD ([], [])
    else ([], [])

/-- What must hold of the bodies: each satisfies `BodyRel` for its own dead
    slots. -/
def BodiesOk (n nl : Nat) (bodies : List (String × Cmds × Cmds)) (D : Dead) : Prop :=
  ∀ b ∈ bodies, BodyRel n nl D (D b.1).1 (D b.1).2 b.2.1 b.2.2

theorem bodies_agree (n nl : Nat) (bodies : List (String × Cmds × Cmds))
    (ds : List (String × List Nat × List Nat)) (h : BodiesOk n nl bodies (deadOf bodies ds))
    (d : Nat) :
    Agree n (deadOf bodies ds) (oracleN n nl (bodyOf true bodies) d)
      (oracleN n nl (bodyOf false bodies) d) := by
  refine oracleN_agree n nl _ _ _ (fun g => ?_) d
  cases hf : bodies.find? (·.1 == g) with
  | none =>
    have hd : deadOf bodies ds g = ([], []) := by simp [deadOf, hf]
    simp only [bodyOf, hf, hd]
    exact bodyRel_self rfl
  | some b =>
    have hb := h b (List.mem_of_find?_eq_some hf)
    have hg : b.1 = g := by simpa using List.find?_some hf
    rw [hg] at hb
    simp only [bodyOf, hf, if_true, Bool.false_eq_true, if_false]
    exact hb

/-- The end-to-end claim about the actual file texts. -/
def Verified (refFiles candFiles : List (String × String)) (f : String) : Prop :=
  ∃ (modular helpers : Bool) (ref cand : Cmds) (t : Parse.Tab) (obs : List Nat) (consts : List (Nat × Val))
    (roots flds : List Nat) (bodies : List (String × Cmds × Cmds))
    (ds : List (String × List Nat × List Nat)),
    Parse.resolvePair modular helpers refFiles candFiles f = .ok (ref, cand, t, bodies) ∧
    Scan.violations t ref cand bodies = [] ∧
    obs = Scan.obsSlots f t ref bodies ∧ consts = constSlots t.slots ∧
    roots = List.range t.roots.size ∧ flds = fieldIds t ∧
    EquivSpec t.slots.size t.roots.size (deadOf bodies ds) ref cand obs consts roots flds ∧
    BodiesOk t.slots.size t.roots.size bodies (deadOf bodies ds)

/-- What `Verified` means for the real programs: at every recursion depth
    bound `d`, the reference (its recursive functions running their
    reference bodies) and the candidate (running theirs) agree
    observably. Every terminating execution is the depth-`d` one for all
    large enough `d`. -/
theorem Verified.sound {refFiles candFiles : List (String × String)} {f : String}
    (h : Verified refFiles candFiles f) :
    ∃ (modular helpers : Bool) (ref cand : Cmds) (t : Parse.Tab) (bodies : List (String × Cmds × Cmds)),
      Parse.resolvePair modular helpers refFiles candFiles f = .ok (ref, cand, t, bodies) ∧
      Scan.violations t ref cand bodies = [] ∧
      ∀ d, ObsEq t.slots.size t.roots.size
        (oracleN t.slots.size t.roots.size (bodyOf true bodies) d)
        (oracleN t.slots.size t.roots.size (bodyOf false bodies) d)
        ref cand (Scan.obsSlots f t ref bodies) (constSlots t.slots) (List.range t.roots.size)
        (fieldIds t) := by
  obtain ⟨modular, helpers, ref, cand, t, obs, consts, roots, flds, bodies, ds, hr, hs, ho, hc, hro, hf, he, hb⟩ := h
  refine ⟨modular, helpers, ref, cand, t, bodies, hr, hs, fun d => ?_⟩
  obtain ⟨O, J1, J2, e1, e2⟩ := agree_wrap (bodies_agree _ _ bodies ds hb d)
    (oracleN_tidy _ _ _ _) (oracleN_tidy _ _ _ _)
  rw [e1, e2]
  subst ho hc hro hf
  exact he _ _ _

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
        unfold EquivSpec ObsEq
        intro O J1 J2 sc len0 ih iv j hpre hlen
        simp only [$ls,*, run, initSlots, initLs, initL, Cmds.ofList, St.get, St.list,
          Nat.reduceAdd,
          List.forall_mem_cons, List.forall_mem_nil, List.mem_cons, List.mem_nil_iff,
          or_false, forall_eq_or_imp, forall_eq, and_true, true_and, implies_true] at hpre hlen ⊢
        all_goals mc_symexec
        all_goals mc_finish
        all_goals bv_decide (config := { timeout := $t })))

/-- The proof tactic for `BodyRel`: run both bodies from arbitrary states
    that agree outside the dead slots, then compare the final states
    component by component. -/
syntax "mc_body" "[" Lean.Parser.Tactic.simpLemma,* "]" (num)? : tactic

macro_rules
  | `(tactic| mc_body [$ls,*]) => `(tactic| mc_body [$ls,*] 10)
  | `(tactic| mc_body [$ls,*] $t:num) =>
    `(tactic| (
        unfold BodyRel
        intro O J1 J2 sc sc' len0 ih iv
        simp only [$ls,*, mkSt, mkLs, initSlots, entry, Nat.reduceAdd, memN, Nat.reduceBEq,
          true_or_p, false_or_p, or_false_p, cond_true_p, cond_false_p]
        all_goals mc_symexec
        all_goals try simp only [hide_mk, initSlots, getAt, memN, Nat.reduceAdd, Nat.reduceBEq,
          true_or_p, false_or_p, or_false_p, cond_true_p, cond_false_p,
          St.mk.injEq, List.cons.injEq, LSt.mk.injEq, and_true, true_and,
          and_self, eq_self_iff_true, List.append_assoc, List.cons_append, List.nil_append,
          List.append_nil]
        all_goals mc_finish
        all_goals bv_decide (config := { timeout := $t })))

end Mcf
