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

/-- What an observer sees of two final states: the slots `obs`, the effects
    that happened, and every element of the storage lists. -/
def Same (obs roots flds : List Nat) (a b : St) : Prop :=
  (∀ k ∈ obs, a.get k = b.get k) ∧ live a.out = live b.out ∧
  ∀ r ∈ roots, (a.list r).len = (b.list r).len ∧
    ∀ j, inRange j (a.list r).len = true → cellEq (a.list r) (b.list r) flds j = true

/-- The per-pair statement `mc_equiv` proves: from every initial state that
    satisfies the preconditions, with calls answered as the plan `P` allows
    (Mcf/Dead.lean), if the reference terminates then so does the candidate,
    and they agree. The reference's calls of `u` are unrolled `k` times. The
    element index `j` is universally quantified, so the storage part says
    "every in-range element agrees". -/
def EquivSpec (n nl : Nat) (P : Plan) (E : String → Cmds) (u : String) (k : Nat) (ref cand : Cmds)
    (obs : List Nat) (consts : List (Nat × Val)) (roots flds : List Nat) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val) (j : Val),
    (∀ p ∈ consts, sc p.1 = p.2) → (∀ r ∈ roots, (0 : Val).sle (len0 r) = true) →
    (run (unf n nl E u k (wrap n nl P O J1)) n nl ref ⟨sc, len0, ih, iv⟩).bad = false →
    (run (wrapC n nl P O J2) n nl cand ⟨sc, len0, ih, iv⟩).bad = false ∧
    (∀ x ∈ obs, (run (unf n nl E u k (wrap n nl P O J1)) n nl ref ⟨sc, len0, ih, iv⟩).get x =
                (run (wrapC n nl P O J2) n nl cand ⟨sc, len0, ih, iv⟩).get x) ∧
    (run (unf n nl E u k (wrap n nl P O J1)) n nl ref ⟨sc, len0, ih, iv⟩).out =
      (run (wrapC n nl P O J2) n nl cand ⟨sc, len0, ih, iv⟩).out ∧
    (∀ r ∈ roots,
      ((run (unf n nl E u k (wrap n nl P O J1)) n nl ref ⟨sc, len0, ih, iv⟩).list r).len =
        ((run (wrapC n nl P O J2) n nl cand ⟨sc, len0, ih, iv⟩).list r).len ∧
      (inRange j ((run (unf n nl E u k (wrap n nl P O J1)) n nl ref ⟨sc, len0, ih, iv⟩).list r).len = true →
        cellEq ((run (unf n nl E u k (wrap n nl P O J1)) n nl ref ⟨sc, len0, ih, iv⟩).list r)
               ((run (wrapC n nl P O J2) n nl cand ⟨sc, len0, ih, iv⟩).list r) flds j = true))

/-- One side's bodies of the recursive functions (`true` = reference). -/
def bodyOf (side : Bool) (bodies : List (String × Cmds × Cmds)) (g : String) : Cmds :=
  match bodies.find? (·.1 == g) with
  | some b => if side then b.2.1 else b.2.2
  | none => .nil

abbrev DeadL := List (String × List Nat × List Nat)
abbrev ConL := List (String × String × Pre)
abbrev SumL := List (String × Pre × Cmds)

/-- The plan given by lists; contracts only for functions in `bodies`. -/
def planOf (bodies : List (String × Cmds × Cmds)) (ds : DeadL) (cs : ConL) (ss : SumL) : Plan where
  dead g := ((ds.find? (·.1 == g)).map (·.2)).getD ([], [])
  con h := if (bodies.find? (·.1 == h)).isSome then
      ((cs.find? (·.1 == h)).map fun c => ⟨c.2.1, c.2.2⟩).getD ⟨h, []⟩
    else ⟨h, []⟩
  sum g := (ss.find? (·.1 == g)).map (·.2)

/-- What must hold of the bodies (`PlanOk`), one obligation per entry. -/
structure BodiesOk (n nl : Nat) (bodies : List (String × Cmds × Cmds)) (P : Plan) (ds : DeadL)
    (ss : SumL) : Prop where
  self : ∀ d ∈ ds, d.2.1 = [] ∨
    SelfRel n nl P (P.dead d.1).1 (P.dead d.1).2 (bodyOf true bodies d.1)
  con : ∀ b ∈ bodies, ∃ u k, BodyRel n nl P (bodyOf true bodies) u k (P.dead (P.con b.1).fn).2
    (P.con b.1).pre (bodyOf true bodies (P.con b.1).fn) b.2.2
  sum : ∀ s ∈ ss, (∃ u k, BodyRel n nl P (bodyOf true bodies) u k (P.dead s.1).2 s.2.1
      (bodyOf true bodies s.1) s.2.2) ∧
    callsAllL false (fun _ => false) s.2.2 = true ∧
    ∃ q : List String, (∀ g ∈ q, callsAllL true q.contains (bodyOf true bodies g) = true) ∧
      q.contains s.1 = true

theorem BodiesOk.plan {n nl bodies ds cs ss} (h : BodiesOk n nl bodies (planOf bodies ds cs ss) ds ss) :
    PlanOk n nl (planOf bodies ds cs ss) (bodyOf true bodies) (bodyOf false bodies) := by
  refine ⟨fun g hg => ?_, fun g => ?_, fun g pre code hg => ?_⟩
  · cases hf : ds.find? (·.1 == g) with
    | none => simp [planOf, hf] at hg
    | some d =>
      have he : d.1 = g := by simpa using List.find?_some hf
      have := h.self d (List.mem_of_find?_eq_some hf)
      rw [he] at this
      refine this.resolve_left fun h0 => hg ?_
      simp [planOf, hf, h0]
  · cases hf : bodies.find? (·.1 == g) with
    | none =>
      have hc : (planOf bodies ds cs ss).con g = ⟨g, []⟩ := by simp [planOf, hf]
      have h1 : bodyOf true bodies g = .nil := by simp [bodyOf, hf]
      have h2 : bodyOf false bodies g = .nil := by simp [bodyOf, hf]
      rw [hc]
      simp only [h1, h2]
      exact ⟨"", 0, fun O J1 J2 sc len0 ih iv _ _ => by simp only [runList]⟩
    | some b =>
      have hb := h.con b (List.mem_of_find?_eq_some hf)
      have he : b.1 = g := by simpa using List.find?_some hf
      rw [he] at hb
      have h2 : bodyOf false bodies g = b.2.2 := by simp [bodyOf, hf]
      rw [h2]; exact hb
  · cases hf : ss.find? (·.1 == g) with
    | none => simp [planOf, hf] at hg
    | some s =>
      have he : s.1 = g := by simpa using List.find?_some hf
      have h' := h.sum s (List.mem_of_find?_eq_some hf)
      have hs : s.2 = (pre, code) := by simpa [planOf, hf] using hg
      rw [he, hs] at h'
      obtain ⟨h1, h2, q, h3, h4⟩ := h'
      exact ⟨h1, h2, q.contains, fun g hg => h3 g (by simpa using hg), h4⟩

/-- The end-to-end claim about the actual file texts. Everything under the
    `∃` is chosen by the proof generator or by the rewrite's author; the
    trusted parts are `resolvePair`, `Scan` and the shape of `EquivSpec`. -/
def Verified (refFiles candFiles : List (String × String)) (f : String) : Prop :=
  ∃ (modular helpers : Bool) (ref cand : Cmds) (t : Parse.Tab) (obs : List Nat) (consts : List (Nat × Val))
    (roots flds : List Nat) (bodies : List (String × Cmds × Cmds))
    (ds : DeadL) (cs : ConL) (ss : SumL) (u : String) (k : Nat),
    Parse.resolvePair modular helpers refFiles candFiles f = .ok (ref, cand, t, bodies) ∧
    Scan.violations t ref cand bodies (fun h => ((planOf bodies ds cs ss).con h).fn) = [] ∧
    obs = Scan.obsSlots f t ref bodies ∧ consts = constSlots t.slots ∧
    roots = List.range t.roots.size ∧ flds = fieldIds t ∧ 0 < t.slots.size ∧
    EquivSpec t.slots.size t.roots.size (planOf bodies ds cs ss) (bodyOf true bodies) u k
      ref cand obs consts roots flds ∧
    BodiesOk t.slots.size t.roots.size bodies (planOf bodies ds cs ss) ds ss

/-- What `Verified` means for the real programs, from every initial state
    `I` that satisfies the preconditions: if the reference terminates (within
    recursion depth `d`), then the candidate terminates (within some depth
    `d'`), and an observer cannot tell their final states apart. -/
theorem Verified.sound {refFiles candFiles : List (String × String)} {f : String}
    (h : Verified refFiles candFiles f) :
    ∃ (modular helpers : Bool) (ref cand : Cmds) (t : Parse.Tab) (bodies : List (String × Cmds × Cmds))
      (like : String → String),
      Parse.resolvePair modular helpers refFiles candFiles f = .ok (ref, cand, t, bodies) ∧
      Scan.violations t ref cand bodies like = [] ∧
      ∀ (I : Init), (∀ p ∈ constSlots t.slots, I.sc p.1 = p.2) →
        (∀ r ∈ List.range t.roots.size, (0 : Val).sle (I.len0 r) = true) →
        ∀ d, (run (oracleN t.slots.size t.roots.size (bodyOf true bodies) d)
            t.slots.size t.roots.size ref I).bad = false →
          ∃ d', ∀ d'', d' ≤ d'' →
            (run (oracleN t.slots.size t.roots.size (bodyOf false bodies) d'')
              t.slots.size t.roots.size cand I).bad = false ∧
            Same (Scan.obsSlots f t ref bodies) (List.range t.roots.size) (fieldIds t)
              (run (oracleN t.slots.size t.roots.size (bodyOf true bodies) d)
                t.slots.size t.roots.size ref I)
              (run (oracleN t.slots.size t.roots.size (bodyOf false bodies) d'')
                t.slots.size t.roots.size cand I) := by
  obtain ⟨modular, helpers, ref, cand, t, obs, consts, roots, flds, bodies, ds, cs, ss, u, k,
    hr, hs, ho, hc, hro, hf, hn, he, hb⟩ := h
  refine ⟨modular, helpers, ref, cand, t, bodies, _, hr, hs, fun I h1 h2 d hd => ?_⟩
  subst ho hc hro hf
  obtain ⟨O, J1, J2, e1, e2⟩ := plan_sound hn hb.plan ref cand I u k d hd
  obtain ⟨sc, len0, ih, iv⟩ := I
  have H := fun j => he O J1 J2 sc len0 ih iv j h1 h2 (e1.bad.trans hd)
  obtain ⟨d', e2⟩ := e2 (H 0).1
  refine ⟨d', fun d'' hd'' => ?_⟩
  have e3 := e2 d'' hd''
  refine ⟨e3.bad.trans (H 0).1, ?_⟩
  obtain ⟨o1, q1, l1⟩ := e1
  obtain ⟨o3, q3, l3⟩ := e3
  refine ⟨fun x hx => ?_, ?_, fun r hr => ⟨?_, fun j hj => ?_⟩⟩
  · have := (H 0).2.1 x hx
    rw [q1] at this; rw [q3]; exact this
  · rw [q3]
    have := congrArg live (H 0).2.2.1
    rw [q1] at this
    exact (l1.symm.trans this).trans l3.symm
  · have := ((H 0).2.2.2 r hr).1
    rw [q1] at this; rw [q3]; exact this
  · have := ((H j).2.2.2 r hr).2
    rw [q1] at this; rw [q3]; exact this hj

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
        intro O J1 J2 sc len0 ih iv j hpre hlen
        simp only [$ls,*, run, initSlots, initLs, initL, Cmds.ofList, St.get, St.list,
          Nat.reduceAdd,
          List.forall_mem_cons, List.forall_mem_nil, List.mem_cons, List.mem_nil_iff,
          or_false, forall_eq_or_imp, forall_eq, and_true, true_and, implies_true] at hpre hlen ⊢
        all_goals mc_symexec
        all_goals mc_finish
        all_goals bv_decide (config := { timeout := $t })))

/-- The proof tactic for `BodyRel` and `SelfRel`: run both bodies, then
    compare the final states component by component. -/
syntax "mc_body" "[" Lean.Parser.Tactic.simpLemma,* "]" (num)? : tactic

macro_rules
  | `(tactic| mc_body [$ls,*]) => `(tactic| mc_body [$ls,*] 10)
  | `(tactic| mc_body [$ls,*] $t:num) =>
    `(tactic| (
        first
          | (unfold BodyRel; intro O J1 J2 sc len0 ih iv hpre)
          | (unfold SelfRel; intro O J1 J2 sc sc' len0 ih iv; have hpre := True.intro)
        simp only [$ls,*, mkSt, mkLs, initSlots, entry, Nat.reduceAdd, memN, Nat.reduceBEq,
          true_or_p, false_or_p, or_false_p, cond_true_p, cond_false_p, allHold, holds, evalCond,
          St.get, getAt, St.list, getL, lit, pathExists, locOk, locIdx, normIdx, nidx, inRange,
          true_and_p, and_true_p, BitVec.reduceOfInt] at hpre ⊢
        all_goals mc_symexec
        all_goals try simp only [hide_mk, initSlots, getAt, memN, Nat.reduceAdd, Nat.reduceBEq,
          true_or_p, false_or_p, or_false_p, cond_true_p, cond_false_p,
          St.mk.injEq, List.cons.injEq, LSt.mk.injEq, and_true, true_and,
          and_self, eq_self_iff_true, List.append_assoc, List.cons_append, List.nil_append,
          List.append_nil]
        all_goals mc_finish
        all_goals bv_decide (config := { timeout := $t })))

end Mcf
