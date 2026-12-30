import Std.Tactic.BVDecide
import Mcf.Sem
import Mcf.Parse
import Mcf.SymExec
import Mcf.Algebra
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

/-- Two final states agree for an observer, their logs aside: the slots `obs`
    and every element of the storage lists. -/
def Same (obs roots flds : List Nat) (a b : St) : Prop :=
  (∀ k ∈ obs, a.get k = b.get k) ∧
  ∀ r ∈ roots, (a.list r).len = (b.list r).len ∧
    ∀ j, inRange j (a.list r).len = true → cellEq (a.list r) (b.list r) flds j = true

/-- `Match` for the entry point: the reference's final state `r`, the
    candidate's `c`, and an arbitrary index `j` into the lists. -/
def MatchTop (obs roots flds : List Nat) (j : Val) (r c : St) : Prop :=
  c.fail = false ∧ r.bad = c.bad ∧ live r.out = live c.out ∧
  (r.bad = false → (∀ x ∈ obs, r.get x = c.get x) ∧
    ∀ q ∈ roots, (r.list q).len = (c.list q).len ∧
      (inRange j (r.list q).len = true → cellEq (r.list q) (c.list q) flds j = true))

/-- The per-pair statement `mc_equiv` proves: from every initial state that
    satisfies the preconditions, with calls answered as the plan `P` allows
    (Mcf/Dead.lean), both sides do the same. The reference's calls of `u` are
    unrolled `k` times. The element index `j` is universally quantified, so
    the storage part says "every in-range element agrees". -/
def EquivSpec (n nl : Nat) (P : Plan) (on : Bool) (E : String → Cmds) (u : String) (k : Nat) (ref cand : Cmds)
    (obs : List Nat) (consts : List (Nat × Val)) (roots flds : List Nat) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val) (j : Val),
    (∀ p ∈ consts, sc p.1 = p.2) → (∀ r ∈ roots, (0 : Val).sle (len0 r) = true) →
    MatchTop obs roots flds j (run (unf n nl E u k (wrap n nl (P.cut on) O J1)) n nl ref ⟨sc, len0, ih, iv⟩)
      (run (wrapC n nl P O J2) n nl cand ⟨sc, len0, ih, iv⟩)

/-- One side's bodies of the recursive functions (`true` = reference). -/
def bodyOf (side : Bool) (bodies : List (String × Cmds × Cmds)) (g : String) : Cmds :=
  match bodies.find? (·.1 == g) with
  | some b => if side then b.2.1 else b.2.2
  | none => .nil

abbrev DeadL := List (String × List Nat × List Nat)
abbrev ConL := List (String × String × Pre)
abbrev SumL := List (String × Sum)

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
  con : ∀ b ∈ bodies, ∃ on u k, BodyRel n nl P on (bodyOf true bodies) u k (P.dead (P.con b.1).fn).2
    (P.con b.1).pre (bodyOf true bodies (P.con b.1).fn) b.2.2
  sum : ∀ s ∈ ss, (∃ u k, SumRel n nl P (bodyOf true bodies) u k (P.dead s.1).2 s.2.pre
      (bodyOf true bodies s.1) s.2.code) ∧
    TermRel n nl s.1 s.2.pre s.2.rank (bodyOf true bodies s.1) ∧
    ∃ q : List String, (∀ g ∈ q, callsAllL true q.contains (bodyOf true bodies g) = true) ∧
      q.contains s.1 = true

/-- Only slots nobody else can see may be ignored on entry. -/
def scratchOnly (hid : List Nat) (ds : DeadL) : Bool := ds.all fun d => d.2.1.all (memN hid)

theorem memN_mem {l : List Nat} {k : Nat} (h : memN l k = true) : k ∈ l := by
  induction l with
  | nil => simp at h
  | cons a l ih =>
    simp only [memN, Bool.or_eq_true, beq_iff_eq] at h
    rcases h with h | h
    · exact h ▸ List.mem_cons_self
    · exact List.mem_cons_of_mem _ (ih h)

theorem BodiesOk.plan {n nl hid bodies ds cs ss} (h : BodiesOk n nl bodies (planOf bodies ds cs ss) ds ss)
    (hs : scratchOnly hid ds = true) :
    PlanOk n nl hid (planOf bodies ds cs ss) (bodyOf true bodies) (bodyOf false bodies) := by
  refine ⟨⟨fun g k hk => ?_, fun g hg => ?_, fun g σ hg => ?_⟩, fun g => ?_⟩
  rotate_right
  · cases hf : bodies.find? (·.1 == g) with
    | none =>
      have hc : (planOf bodies ds cs ss).con g = ⟨g, []⟩ := by simp [planOf, hf]
      have h1 : bodyOf true bodies g = .nil := by simp [bodyOf, hf]
      have h2 : bodyOf false bodies g = .nil := by simp [bodyOf, hf]
      rw [hc]
      simp only [h1, h2]
      exact ⟨false, "", 0, fun O J1 J2 sc len0 ih iv _ => by
        simp only [runList]; exact ⟨rfl, rfl, rfl, fun _ => rfl⟩⟩
    | some b =>
      have hb := h.con b (List.mem_of_find?_eq_some hf)
      have he : b.1 = g := by simpa using List.find?_some hf
      rw [he] at hb
      have h2 : bodyOf false bodies g = b.2.2 := by simp [bodyOf, hf]
      rw [h2]; exact hb
  · cases hf : ds.find? (·.1 == g) with
    | none => simp [planOf, hf] at hk
    | some d =>
      have hd := List.all_eq_true.1 hs d (List.mem_of_find?_eq_some hf)
      have hk : memN d.2.1 k = true := by simpa [planOf, hf] using hk
      exact List.all_eq_true.1 hd k (memN_mem hk)
  · cases hf : ds.find? (·.1 == g) with
    | none => simp [planOf, hf] at hg
    | some d =>
      have he : d.1 = g := by simpa using List.find?_some hf
      have := h.self d (List.mem_of_find?_eq_some hf)
      rw [he] at this
      refine this.resolve_left fun h0 => hg ?_
      simp [planOf, hf, h0]
  · cases hf : ss.find? (·.1 == g) with
    | none => simp [planOf, hf] at hg
    | some s =>
      have he : s.1 = g := by simpa using List.find?_some hf
      have h' := h.sum s (List.mem_of_find?_eq_some hf)
      have hs : s.2 = σ := by simpa [planOf, hf] using hg
      rw [he, hs] at h'
      obtain ⟨h1, h2, q, h3, h4⟩ := h'
      exact ⟨h1, h2, q.contains, fun g hg => h3 g (by simpa using hg), h4⟩

/-- The end-to-end claim about the actual file texts. Everything under the
    `∃` is chosen by the proof generator or by the rewrite's author; the
    trusted parts are `resolvePair`, `Scan` and what `Verified.sound` says. -/
def Verified (refFiles candFiles : List (String × String)) (f : String) : Prop :=
  ∃ (modular helpers : Bool) (ref cand : Cmds) (t : Parse.Tab) (obs : List Nat) (consts : List (Nat × Val))
    (roots flds : List Nat) (bodies : List (String × Cmds × Cmds))
    (ds : DeadL) (cs : ConL) (ss : SumL) (on : Bool) (u : String) (k : Nat),
    Parse.resolvePair modular helpers refFiles candFiles f = .ok (ref, cand, t, bodies) ∧
    Scan.violations t ref cand bodies (fun h => ((planOf bodies ds cs ss).con h).fn) = [] ∧
    obs = Scan.obsSlots f t ref bodies ∧ consts = constSlots t.slots ∧
    roots = List.range t.roots.size ∧ flds = fieldIds t ∧ 0 < t.slots.size ∧
    scratchOnly (Scan.hidSlots t) ds = true ∧
    EquivSpec t.slots.size t.roots.size (planOf bodies ds cs ss) on (bodyOf true bodies) u k
      ref cand obs consts roots flds ∧
    BodiesOk t.slots.size t.roots.size bodies (planOf bodies ds cs ss) ds ss

/-- One side's run with recursion depth at most `d`: the real run if that
    ends within `d`; else (`bad`) what it does until it gets that deep. -/
def runTo (t : Parse.Tab) (E : String → Cmds) (p : Cmds) (I : Init) (d : Nat) : St :=
  run (oracleN t.slots.size t.roots.size (Scan.hidSlots t) E d) t.slots.size t.roots.size p I

theorem MatchTop.logR {R : LogRel} {obs roots flds j r c} (h : MatchTop obs roots flds j r c) :
    R.F (live r.out) (live c.out) := h.2.2.1 ▸ R.refl _
theorem MatchTop.logC {R : LogRel} {obs roots flds j r c} (h : MatchTop obs roots flds j r c) :
    R.F (live c.out) (live r.out) := h.2.2.1 ▸ R.refl _

/-- What `Verified` means for the real programs, from every initial state
    `I` that satisfies the preconditions, whether they end or run forever.
    The log of a run (`live`) lists its effects, and at every call of a
    recursive function a snapshot of the scores (scratch excepted) and
    storage at that moment.

    1. Everything the candidate does, the reference does: for every depth
       `d'` the candidate's log is the beginning of the reference's, except
       that some of the reference's snapshots may be missing (`Skip`). So at
       every call the candidate ever makes, others see what they would have
       seen at some moment of the reference's run, after the same effects.
       And if the candidate ends, so does the reference, in the same state.
    2. The candidate gets as far as the reference: every effect of the
       reference happens in the candidate, in the same order. And if the
       reference ends, so does the candidate, in the same state. -/
theorem Verified.sound {refFiles candFiles : List (String × String)} {f : String}
    (h : Verified refFiles candFiles f) :
    ∃ (modular helpers : Bool) (ref cand : Cmds) (t : Parse.Tab) (bodies : List (String × Cmds × Cmds))
      (like : String → String),
      Parse.resolvePair modular helpers refFiles candFiles f = .ok (ref, cand, t, bodies) ∧
      Scan.violations t ref cand bodies like = [] ∧
      ∀ (I : Init), (∀ p ∈ constSlots t.slots, I.sc p.1 = p.2) →
        (∀ r ∈ List.range t.roots.size, (0 : Val).sle (I.len0 r) = true) →
        let R := runTo t (bodyOf true bodies) ref I
        let C := runTo t (bodyOf false bodies) cand I
        let Eq := Same (Scan.obsSlots f t ref bodies) (List.range t.roots.size) (fieldIds t)
        (∀ d', ∃ d0, ∀ d, d0 ≤ d →
          (∃ p x, live (R d).out = p ++ x ∧ Skip (live (C d').out) p) ∧
          ((C d').bad = false → (R d).bad = false ∧ Skip (live (C d').out) (live (R d).out) ∧ Eq (R d) (C d'))) ∧
        (∀ d, ∃ d0, ∀ d', d0 ≤ d' →
          effs (live (R d).out) <+: effs (live (C d').out) ∧
          ((R d).bad = false → (C d').bad = false ∧ effs (live (R d).out) = effs (live (C d').out) ∧
            Eq (R d) (C d'))) := by
  obtain ⟨modular, helpers, ref, cand, t, obs, consts, roots, flds, bodies, ds, cs, ss, on, u, k,
    hr, hv, ho, hc, hro, hf, hn, hs, he, hb⟩ := h
  refine ⟨modular, helpers, ref, cand, t, bodies, _, hr, hv, fun I h1 h2 => ?_⟩
  subst ho hc hro hf
  have ok := hb.plan hs
  obtain ⟨sc, len0, ih, iv⟩ := I
  have same : ∀ {a b a' b' : St} {o o' : Log},
      (∀ j, MatchTop (Scan.obsSlots f t ref bodies) (List.range t.roots.size) (fieldIds t) j a' b') →
      a'.bad = false → a = a'.withOut o → b = b'.withOut o' →
      Same (Scan.obsSlots f t ref bodies) (List.range t.roots.size) (fieldIds t) a b := by
    intro a b a' b' o o' H hb ea eb
    subst ea eb
    exact ⟨((H 0).2.2.2 hb).1, fun r hr => ⟨(((H 0).2.2.2 hb).2 r hr).1, fun j => (((H j).2.2.2 hb).2 r hr).2⟩⟩
  have flip : ∀ {a b : St} {o : Log}, a = b.withOut o → b = a.withOut b.out := fun e => by rw [e]; rfl
  refine ⟨fun d' => ?_, fun d => ?_⟩
  · obtain ⟨O, J1, J2, e1, d0, e2⟩ := plan_bwd hn ok ref cand ⟨sc, len0, ih, iv⟩ on u k d'
    have H := fun j => he O J1 J2 sc len0 ih iv j h1 h2
    refine ⟨d0, fun d hd => ?_⟩
    have e1 := e1 (H 0).1
    have e2 := e2 d hd
    have m := MatchTop.logC (R := RM) (H 0)
    refine ⟨RM.transP e1.log (RM.transP (RM.fp m) e2.log), fun hc => ?_⟩
    obtain ⟨o1, q1, l1⟩ := e1.1 hc
    have c1 := (e1.1 hc).bad.symm.trans hc
    have c2 := (H 0).2.1.trans c1
    obtain ⟨o2, q2, l2⟩ := e2.1 c2
    exact ⟨(e2.1 c2).bad.symm.trans c2, RM.trans (e1.1 hc).log (RM.trans m (e2.1 c2).log),
      same H c2 (flip q2) q1⟩
  · obtain ⟨O, J1, J2, e1, e2⟩ := plan_fwd hn ok ref cand ⟨sc, len0, ih, iv⟩ on u k d
    have H := fun j => he O J1 J2 sc len0 ih iv j h1 h2
    obtain ⟨d0, e2⟩ := e2 (H 0).1
    refine ⟨d0, fun d' hd => ?_⟩
    have e2 := e2 d' hd
    have m := MatchTop.logR (R := RE) (H 0)
    refine ⟨RE.transP e1.log (RE.transP (RE.fp m) e2.log), fun hc => ?_⟩
    obtain ⟨o1, q1, l1⟩ := e1.1 hc
    have c1 := (e1.1 hc).bad.symm.trans hc
    have c2 := (H 0).2.1.symm.trans c1
    obtain ⟨o2, q2, l2⟩ := e2.1 c2
    exact ⟨(e2.1 c2).bad.symm.trans c2, RE.trans (e1.1 hc).log (RE.trans m (e2.1 c2).log),
      same H c1 q1 (flip q2)⟩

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
        all_goals simp only [MatchTop, $ls,*, List.forall_mem_cons, List.forall_mem_nil, List.mem_cons,
          List.mem_nil_iff, or_false, forall_eq_or_imp, forall_eq, false_implies, and_true, true_and, implies_true]
        all_goals mc_finish
        all_goals mc_decide $t))

/-- The proof tactic for the obligations on bodies: run both bodies, then
    compare the final states component by component. -/
syntax "mc_body" "[" Lean.Parser.Tactic.simpLemma,* "]" (num)? : tactic

macro_rules
  | `(tactic| mc_body [$ls,*]) => `(tactic| mc_body [$ls,*] 10)
  | `(tactic| mc_body [$ls,*] $t:num) =>
    `(tactic| (
        first
          | (unfold BodyRel; intro O J1 J2 sc len0 ih iv hpre)
          | (unfold SelfRel; intro O J1 J2 sc sc' len0 ih iv; have hpre := True.intro)
          | (unfold SumRel; intro O J1 sc len0 ih iv hpre)
          | (unfold TermRel; intro O sc len0 ih iv hpre)
        simp only [$ls,*, mkSt, mkLs, initSlots, entry, Nat.reduceAdd, memN, Nat.reduceBEq,
          true_or_p, false_or_p, or_false_p, cond_true_p, cond_false_p, allHold, holds, evalCond,
          St.get, getAt, St.list, getL, lit, pathExists, locOk, locIdx, normIdx, nidx, inRange,
          true_and_p, and_true_p, BitVec.reduceOfInt] at hpre ⊢
        mc_pin hpre
        all_goals mc_symexec
        all_goals try simp only [Match, Ends, view_mk, initSlots, getAt, memN, Nat.reduceAdd, Nat.reduceBEq,
          true_or_p, false_or_p, or_false_p, cond_true_p, cond_false_p,
          St.mk.injEq, List.cons.injEq, LSt.mk.injEq, and_true, true_and,
          and_self, eq_self_iff_true, List.append_assoc, List.cons_append, List.nil_append,
          List.append_nil]
        all_goals mc_finish
        all_goals mc_decide $t))

end Mcf
