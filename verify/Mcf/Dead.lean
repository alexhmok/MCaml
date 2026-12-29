import Mcf.Norm
import Mcf.Cover

/-
  Relating recursive functions of the reference and the candidate.

  A `Plan` says how the two sides' recursive functions correspond. The proof
  generator (or the author of a rewrite) chooses it, and NOTHING in it is
  trusted: every entry is an obligation on the bodies, and a wrong one only
  makes a proof fail.

  * `dead g = (I, U)`: the reference function `g` does not depend on the
    entry values of the slots `I`, and callers do not depend on the exit
    values of `U` (`SelfRel`, `hide`).
  * `con h = ⟨g, pre⟩`: the candidate function `h` does what the reference
    function `g` does, when it is entered with `pre` holding. A call of `h`
    without `pre` counts as `bad`, and a candidate must never be `bad` when
    the reference is not: so `pre` is PROVED at every call, by the caller,
    and may be assumed in the body (`BodyRel`). By default `h` stands for
    the reference function of the same name, with no condition.
  * `sum g = some (pre, code)`: entered with `pre`, the reference function
    `g` ends like the straight-line program `code` (a closed form of a
    loop). Proved by induction: one iteration, then `code`, is `code`.

  An obligation may also unroll the reference (`unf`): its calls of one
  function run that function's body, to a fixed depth.

  The theorem (`plan_sound`): whenever the reference terminates, the
  candidate does, and what it does agrees.
-/
namespace Mcf

@[simp] def memN : List Nat → Nat → Bool
  | [], _ => false
  | d :: ds, k => (k == d) || memN ds k

abbrev Dead := String → List Nat × List Nat
abbrev Pre := List (Bool × Cond)

structure Con where
  fn : String
  pre : Pre
  deriving Repr, DecidableEq

structure Plan where
  dead : Dead
  con : String → Con
  sum : String → Option (Pre × Cmds)

/-- `0` in the slots of `I`, and everywhere if the call is gated off (`h`). -/
@[simp] def maskSc (h : Bool) (I : List Nat) (i : Nat) : List Val → List Val
  | [] => []
  | v :: vs => (bif h || memN I i then 0 else v) :: maskSc h I (i + 1) vs

/-- What a call may depend on. -/
def dull (I : List Nat) (s : St) : St := ⟨maskSc s.halted I 0 s.sc, s.ls, s.halted, [], false⟩

/-- What a caller may depend on. -/
def hide (n : Nat) (U : List Nat) (r : St) : St :=
  ⟨initSlots (fun k => bif memN U k then 0 else getAt r.sc k) 0 n, r.ls, false, r.out, r.bad⟩

/-- `r`, with the slots of `U` given by `j`. -/
def blend (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) : St :=
  ⟨initSlots (fun k => bif memN U k then j k else getAt r.sc k) 0 n, r.ls, false, r.out, r.bad⟩

/-- `r` if `a`, else `o`; no effects (`Quiet`); `bad` as in `o`. -/
def mix (n nl : Nat) (a : Bool) (r o : St) : St :=
  ⟨initSlots (fun k => bif a then getAt r.sc k else getAt o.sc k) 0 n,
   mkLs (fun i => bif a then (getL r.ls i).len else (getL o.ls i).len)
     (fun i j k => bif a then (getL r.ls i).has j k else (getL o.ls i).has j k)
     (fun i j k => bif a then (getL r.ls i).val j k else (getL o.ls i).val j k) 0 nl,
   false, [], o.bad⟩

/-- An oracle for code without calls. -/
def noO : Oracle := fun _ s => s

/-- A reference function's answer: `O`'s, or its summary's; junk `j` in the
    dead slots. -/
def answer (n nl : Nat) (P : Plan) (O : Oracle) (g : String) (s : St) (j : Nat → Val) : St :=
  match P.sum g with
  | none => blend n (P.dead g).2 (O g (dull (P.dead g).1 s)) j
  | some (pre, code) =>
      blend n (P.dead g).2 (mix n nl (allHold (norm n nl s) pre)
        (runList noO true code (norm n nl s)) (O g (dull (P.dead g).1 s))) j

/-- Contents of the slots a call leaves arbitrary. -/
abbrev Junk := String → St → Nat → Val

/-- Calls of the reference. -/
def wrap (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) : Oracle :=
  fun g s => answer n nl P O g s (J g s)

/-- `r`, and `bad` unless `ok`. -/
def demand (ok : Bool) (r : St) : St := ⟨r.sc, r.ls, r.halted, r.out, r.bad || !ok⟩

/-- Calls of the candidate. -/
def wrapC (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) : Oracle :=
  fun h s => demand (allHold (norm n nl s) (P.con h).pre) (answer n nl P O (P.con h).fn s (J h s))

/-- `W`, with calls of `u` unrolled `k` times. -/
def unf (n nl : Nat) (E : String → Cmds) (u : String) : Nat → Oracle → Oracle
  | 0, W => W
  | k + 1, W => fun g s =>
      bif u == g then tidy n (runList (unf n nl E u k W) true (E g) (norm n nl s)) else W g s

/-! ### The obligations -/

/-- The reference body `a` (its calls of `u` unrolled `k` times) and the
    candidate body `b`, from the same state, which satisfies `pre`: if the
    reference terminates, both end alike outside `U`. -/
def BodyRel (n nl : Nat) (P : Plan) (E : String → Cmds) (u : String) (k : Nat) (U : List Nat)
    (pre : Pre) (a b : Cmds) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val),
    allHold (mkSt n nl (entry sc) len0 ih iv) pre = true →
    (runList (unf n nl E u k (wrap n nl P O J1)) true a (mkSt n nl (entry sc) len0 ih iv)).bad = false →
    hide n U (runList (unf n nl E u k (wrap n nl P O J1)) true a (mkSt n nl (entry sc) len0 ih iv)) =
    hide n U (runList (wrapC n nl P O J2) true b (mkSt n nl (entry sc) len0 ih iv))

/-- The reference body `a`, from two states that agree outside `I`. -/
def SelfRel (n nl : Nat) (P : Plan) (I U : List Nat) (a : Cmds) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc sc' len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val),
    (runList (wrap n nl P O J1) true a (mkSt n nl (entry sc) len0 ih iv)).bad = false →
    hide n U (runList (wrap n nl P O J1) true a (mkSt n nl (entry sc) len0 ih iv)) =
    hide n U (runList (wrap n nl P O J2) true a
      (mkSt n nl (entry fun k => bif memN I k then sc' k else sc k) len0 ih iv))

mutual
/-- Every function `c` calls as an oracle satisfies `p`; with `q`, `c` also
    has no effects. -/
def callsAll (q : Bool) (p : String → Bool) : Cmd → Bool
  | .exec _ c | .retRun c | .retCall c => callsAll q p c
  | .call _ _ _ b => callsAllL q p b
  | .rcall g _ _ => p g
  | .effect _ _ => !q
  | _ => true
def callsAllL (q : Bool) (p : String → Bool) : Cmds → Bool
  | .nil => true
  | .cons c cs => callsAll q p c && callsAllL q p cs
end

/-- The functions `Q` have no effects. -/
def Quiet (E : String → Cmds) (Q : String → Bool) : Prop :=
  ∀ g, Q g = true → callsAllL true Q (E g) = true

/-! ### Lemmas -/

theorem initSlots_congr {f g : Nat → Val} (i n : Nat) (h : ∀ k, k < i + n → f k = g k) :
    initSlots f i n = initSlots g i n := by
  induction n generalizing i with
  | zero => rfl
  | succ n ih =>
    simp only [initSlots]
    rw [h i (by omega), ih (i + 1) (fun k hk => h k (by omega))]

theorem getAt_initSlots (f : Nat → Val) (i n k : Nat) (h : k < n) :
    getAt (initSlots f i n) k = f (i + k) := by
  induction n generalizing i k with
  | zero => omega
  | succ n ih =>
    cases k with
    | zero => rfl
    | succ k =>
      simp only [initSlots, getAt]
      rw [ih (i + 1) k (by omega)]
      congr 1; omega

theorem maskSc_idem (h : Bool) (I : List Nat) (i : Nat) (l : List Val) :
    maskSc h I i (maskSc h I i l) = maskSc h I i l := by
  induction l generalizing i with
  | nil => rfl
  | cons v vs ih => simp only [maskSc, ih]; cases (h || memN I i) <;> rfl

theorem dull_idem (I : List Nat) (s : St) : dull I (dull I s) = dull I s := by
  simp only [dull, maskSc_idem]

theorem maskSc_nil (i : Nat) (l : List Val) : maskSc false [] i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons v vs ih => simp [ih]

/-- States that agree outside `I` have the same reads outside `I`. -/
theorem getAt_of_mask (I : List Nat) (l l' : List Val) (i k : Nat)
    (h : maskSc false I i l = maskSc false I i l') (hk : memN I (i + k) = false) :
    getAt l k = getAt l' k := by
  induction l generalizing l' i k with
  | nil => cases l' with
    | nil => rfl
    | cons _ _ => simp at h
  | cons v vs ih => cases l' with
    | nil => simp at h
    | cons w ws =>
      simp only [maskSc, List.cons.injEq, Bool.false_or] at h
      cases k with
      | zero =>
        simp only [Nat.add_zero] at hk
        simpa [hk] using h.1
      | succ k => exact ih ws (i + 1) k h.2 (by rw [← hk]; congr 1; omega)

/-- `hide`, up to effects that did not happen. -/
def seen (n : Nat) (U : List Nat) (r : St) : St := { hide n U r with out := live r.out }

theorem seen_of_sim {n U} {a b : St} (h : Sim a b) : seen n U a = seen n U b := by
  obtain ⟨o, rfl, e⟩ := h
  simp only [seen, hide, St.withOut, e]

theorem seen_of_hide {n U} {a b : St} (h : hide n U a = hide n U b) : seen n U a = seen n U b := by
  have ho : a.out = b.out := by have := congrArg St.out h; exact this
  simp only [seen, h, ho]

theorem seen_bad {n U} {a b : St} (h : seen n U a = seen n U b) : a.bad = b.bad := by
  have := congrArg St.bad h; exact this

theorem tidy_tidy (n : Nat) (r : St) : tidy n (tidy n r) = tidy n r := by
  simp only [tidy]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem seen_tidy (n : Nat) (U : List Nat) (r : St) : seen n U (tidy n r) = seen n U r := by
  simp only [seen, hide, tidy]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

/-- Filling in `a`'s own dead slots gives `a`. -/
theorem blend_sim {n U} {a r : St} (ht : tidy n a = a) (h : seen n U a = seen n U r) :
    Sim (blend n U r (getAt a.sc)) a := by
  refine ⟨r.out, ?_, (congrArg St.out h).symm⟩
  have h1 : initSlots (fun k => bif memN U k then 0 else getAt a.sc k) 0 n =
      initSlots (fun k => bif memN U k then 0 else getAt r.sc k) 0 n := congrArg St.sc h
  have h2 : a.ls = r.ls := by have := congrArg St.ls h; exact this
  have h3 : a.bad = r.bad := seen_bad h
  conv => rhs; rw [← ht]
  simp only [blend, St.withOut, tidy, h2, h3]
  congr 1
  refine initSlots_congr 0 n fun k hk => ?_
  have h4 := congrArg (getAt · k) h1
  simp only [getAt_initSlots _ 0 n k (by omega : k < n), Nat.zero_add] at h4
  simp only [Nat.zero_add] at hk
  cases hm : memN U k <;> simp [hm] at h4 ⊢
  exact h4.symm

mutual
theorem step_congr {O1 O2 : Oracle} {p : String → Bool} (h : ∀ g, p g = true → O1 g = O2 g) :
    ∀ (c : Cmd) (pc : Bool) (s : St), callsAll false p c = true → step O1 pc c s = step O2 pc c s
  | .exec _ c, _, s, hc => by
      simp only [callsAll] at hc; simp only [step, step_congr h c _ s hc]
  | .retRun c, pc, s, hc => by
      simp only [callsAll] at hc; simp only [step, step_congr h c pc s hc]
  | .retCall c, pc, s, hc => by
      simp only [callsAll] at hc; simp only [step, step_congr h c pc s hc]
  | .call _ false _ b, pc, s, hc => by
      simp only [callsAll] at hc; simp only [step, runList_congr h b pc _ hc]
  | .call _ true _ b, pc, s, hc => by
      simp only [callsAll] at hc; simp only [step, runList_congr h b pc _ hc]
  | .rcall g false _, _, _, hc => by simp only [callsAll] at hc; simp only [step, h g hc]
  | .rcall g true _, _, _, hc => by simp only [callsAll] at hc; simp only [step, h g hc]
  | .set _ _, _, _, _ | .add _ _, _, _, _ | .remove _ _, _, _, _ | .get _, _, _, _
  | .op _ _ _, _, _, _ | .test _, _, _, _ | .ret _, _, _, _ | .sget _, _, _, _
  | .sset _ _, _, _, _ | .sappend _ _, _, _, _ | .sremove _ _, _, _, _
  | .effect _ _, _, _, _ => by simp only [step]
theorem runList_congr {O1 O2 : Oracle} {p : String → Bool} (h : ∀ g, p g = true → O1 g = O2 g) :
    ∀ (cs : Cmds) (pc : Bool) (s : St), callsAllL false p cs = true →
      runList O1 pc cs s = runList O2 pc cs s
  | .nil, _, _, _ => by simp only [runList]
  | .cons c cs, pc, s, hc => by
      simp only [callsAllL, Bool.and_eq_true] at hc
      simp only [runList, step_congr h c _ s hc.1, runList_congr h cs pc _ hc.2]
end

/-- The candidate's `g` is the reference's, with no dead slots on exit. -/
def strict (P : Plan) (g : String) : Bool := (P.dead g).2.isEmpty && P.con g == ⟨g, []⟩

/-- The same body on both sides, calling only such functions. -/
theorem bodyRel_self {n nl : Nat} {P : Plan} {E : String → Cmds} {u : String} {U : List Nat} {pre : Pre}
    {a : Cmds} (h : callsAllL false (strict P) a = true) : BodyRel n nl P E u 0 U pre a a := by
  intro O J1 J2 sc len0 ih iv _ _
  have : ∀ g, strict P g = true → wrap n nl P O J1 g = wrapC n nl P O J2 g := by
    intro g hg
    simp only [strict, Bool.and_eq_true, List.isEmpty_iff, beq_iff_eq] at hg
    funext s
    simp only [wrap, wrapC, hg.2, allHold, demand, answer, hg.1]
    split <;> simp [blend]
  simp only [unf]
  rw [runList_congr this a true _ h]

theorem oracleN_tidy (n nl : Nat) (E : String → Cmds) (d : Nat) (g s) :
    tidy n (oracleN n nl E d g s) = oracleN n nl E d g s := by
  cases d with
  | zero =>
    simp only [oracleN, tidy, lost]
    congr 1
    exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega)]
  | succ d => simp only [oracleN, tidy_tidy]

theorem limit_tidy (n nl : Nat) (E : String → Cmds) (g s) :
    tidy n (limit n nl E g s) = limit n nl E g s := by
  unfold limit
  split
  · exact oracleN_tidy _ _ _ _ _ _
  · exact oracleN_tidy n nl E 0 g s

theorem norm_good (n nl : Nat) (s : St) : Good n nl (norm n nl s) := by
  refine ⟨?_, ?_⟩
  · show (initSlots _ 0 n).length = n
    generalize 0 = i
    induction n generalizing i with
    | zero => rfl
    | succ _ ih => simp only [initSlots, List.length_cons, ih]
  · show (mkLs _ _ _ 0 nl).length = nl
    generalize 0 = i
    induction nl generalizing i with
    | zero => rfl
    | succ _ ih => simp only [mkLs, List.length_cons, ih]

theorem good_mk {n nl : Nat} {s : St} (h : Good n nl s) :
    mkLs (fun i => (getL s.ls i).len) (fun i => (getL s.ls i).has) (fun i => (getL s.ls i).val) 0 nl = s.ls := by
  have := mkLs_getL [] s.ls
  rwa [List.nil_append, List.length_nil, h.2] at this

theorem mix_true {n nl U} {r o : St} (h : Good n nl r) (hq : live r.out = []) (hb : r.bad = o.bad) :
    seen n U (mix n nl true r o) = seen n U r := by
  simp only [seen, hide, mix, Bool.cond_true, good_mk h, hq, hb]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem mix_false {n nl U} {r o : St} (h : o.ls.length = nl) (hq : live o.out = []) :
    seen n U (mix n nl false r o) = seen n U o := by
  have := mkLs_getL [] o.ls
  rw [List.nil_append, List.length_nil, h] at this
  simp only [seen, hide, mix, Bool.cond_false, this, hq]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

/-! ### Effects of quiet functions -/

mutual
theorem step_quiet {O : Oracle} {Q : String → Bool} (H : ∀ g s, Q g = true → live (O g s).out = []) :
    ∀ (c : Cmd) (pc : Bool) (s : St), callsAll true Q c = true →
      live (step O pc c s).st.out = live s.out
  | .set _ _, _, _, _ | .add _ _, _, _, _ | .remove _ _, _, _, _ | .get _, _, _, _
  | .ret _, _, _, _ | .sget _, _, _, _ | .sset _ _, _, _, _ | .sappend _ _, _, _, _
  | .sremove _ _, _, _, _ => by simp only [step, St.setIf, St.setList, St.orHalted]
  | .effect _ _, _, _, h => by simp [callsAll] at h
  | .op _ _ _, _, _, _ => by simp only [step]; rw [(opStep_keep _ _ _ _ _).1]
  | .test _, _, _, _ => by simp only [step]; rw [(applyStores_keep _ _ _ _ _).1]
  | .exec _ c, _, s, h => by
      simp only [callsAll] at h
      simp only [step]; rw [(applyStores_keep _ _ _ _ _).1]; exact step_quiet H c _ s h
  | .retRun c, pc, s, h => by
      simp only [callsAll] at h; simp only [step]; exact step_quiet H c pc s h
  | .retCall c, pc, s, h => by
      simp only [callsAll] at h; simp only [step]; exact step_quiet H c pc s h
  | .call _ tl binds b, pc, s, h => by
      simp only [callsAll] at h
      have h' := (runList_quiet H b pc { bindArgs pc s binds s with halted := false } h).trans
        (congrArg live (bindArgs_keep pc s binds s).1)
      cases tl <;> simp only [step] <;> exact h'
  | .rcall g tl _, pc, s, h => by
      simp only [callsAll] at h
      cases tl <;> simp only [step, St.keepRet, St.sel, live_append, live_map, H g _ h] <;>
        cases pc <;> simp
theorem runList_quiet {O : Oracle} {Q : String → Bool} (H : ∀ g s, Q g = true → live (O g s).out = []) :
    ∀ (cs : Cmds) (pc : Bool) (s : St), callsAllL true Q cs = true →
      live (runList O pc cs s).out = live s.out
  | .nil, _, _, _ => by simp only [runList]
  | .cons c cs, pc, s, h => by
      simp only [callsAllL, Bool.and_eq_true] at h
      simp only [runList]
      rw [runList_quiet H cs pc _ h.2, step_quiet H c _ s h.1]
end

theorem oracleN_quiet {n nl : Nat} {E : String → Cmds} {Q : String → Bool} (h : Quiet E Q) (d : Nat) :
    ∀ g s, Q g = true → live (oracleN n nl E d g s).out = [] := by
  induction d with
  | zero => intro g s _; rfl
  | succ d ih => intro g s hg; exact runList_quiet ih (E g) true (norm n nl s) (h g hg)

/-! ### The oracle does not matter to code without calls -/

mutual
theorem step_noCalls {O1 O2 : Oracle} : ∀ (c : Cmd) (pc : Bool) (s : St),
    callsAll false (fun _ => false) c = true → step O1 pc c s = step O2 pc c s
  | .exec _ c, _, s, hc => by
      simp only [callsAll] at hc; simp only [step, step_noCalls (O1 := O1) (O2 := O2) c _ s hc]
  | .retRun c, pc, s, hc => by
      simp only [callsAll] at hc; simp only [step, step_noCalls (O1 := O1) (O2 := O2) c pc s hc]
  | .retCall c, pc, s, hc => by
      simp only [callsAll] at hc; simp only [step, step_noCalls (O1 := O1) (O2 := O2) c pc s hc]
  | .call _ false _ b, pc, s, hc => by
      simp only [callsAll] at hc
      simp only [step, runList_noCalls (O1 := O1) (O2 := O2) b pc _ hc]
  | .call _ true _ b, pc, s, hc => by
      simp only [callsAll] at hc
      simp only [step, runList_noCalls (O1 := O1) (O2 := O2) b pc _ hc]
  | .rcall _ _ _, _, _, hc => by simp [callsAll] at hc
  | .set _ _, _, _, _ | .add _ _, _, _, _ | .remove _ _, _, _, _ | .get _, _, _, _
  | .op _ _ _, _, _, _ | .test _, _, _, _ | .ret _, _, _, _ | .sget _, _, _, _
  | .sset _ _, _, _, _ | .sappend _ _, _, _, _ | .sremove _ _, _, _, _
  | .effect _ _, _, _, _ => by simp only [step]
theorem runList_noCalls {O1 O2 : Oracle} : ∀ (cs : Cmds) (pc : Bool) (s : St),
    callsAllL false (fun _ => false) cs = true → runList O1 pc cs s = runList O2 pc cs s
  | .nil, _, _, _ => by simp only [runList]
  | .cons c cs, pc, s, hc => by
      simp only [callsAllL, Bool.and_eq_true] at hc
      simp only [runList, step_noCalls (O1 := O1) (O2 := O2) c _ s hc.1,
        runList_noCalls (O1 := O1) (O2 := O2) cs pc _ hc.2]
end

/-! ### Soundness -/

/-- All obligations of a plan. -/
structure PlanOk (n nl : Nat) (P : Plan) (E1 E2 : String → Cmds) : Prop where
  self : ∀ g, (P.dead g).1 ≠ [] → SelfRel n nl P (P.dead g).1 (P.dead g).2 (E1 g)
  con : ∀ h, ∃ u k, BodyRel n nl P E1 u k (P.dead (P.con h).fn).2 (P.con h).pre
    (E1 (P.con h).fn) (E2 h)
  sum : ∀ g pre code, P.sum g = some (pre, code) →
    (∃ u k, BodyRel n nl P E1 u k (P.dead g).2 pre (E1 g) code) ∧
    callsAllL false (fun _ => false) code = true ∧ ∃ Q, Quiet E1 Q ∧ Q g = true

section
variable {n nl : Nat} {P : Plan} {E1 E2 : String → Cmds}

/-- What the induction on the depth proves of the reference's oracle `R`. -/
structure Known (n nl : Nat) (P : Plan) (E2 : String → Cmds) (R : Oracle) : Prop where
  self : ∀ g s t, s.halted = false → dull (P.dead g).1 s = dull (P.dead g).1 t →
    (R g s).bad = false → seen n (P.dead g).2 (R g s) = seen n (P.dead g).2 (R g t)
  con : ∀ h t, t.halted = false → allHold (norm n nl t) (P.con h).pre = true →
    (R (P.con h).fn t).bad = false →
    seen n (P.dead (P.con h).fn).2 (R (P.con h).fn t) =
      seen n (P.dead (P.con h).fn).2 (limit n nl E2 h t)
  sum : ∀ g pre code, P.sum g = some (pre, code) → ∀ t, t.halted = false →
    allHold (norm n nl t) pre = true → (R g t).bad = false →
    seen n (P.dead g).2 (R g t) = seen n (P.dead g).2 (runList noO true code (norm n nl t))
  tidy : ∀ g s, tidy n (R g s) = R g s
  lists : ∀ g s, (R g s).bad = false → (R g s).ls.length = nl
  quiet : ∀ g x, P.sum g = some x → ∀ s, live (R g s).out = []

theorem answer_bad (R : Oracle) (g s j) :
    (answer n nl P R g s j).bad = (R g (dull (P.dead g).1 s)).bad := by
  unfold answer; split <;> rfl

/-- In the slots that matter, `answer` is what the reference does. -/
theorem answer_seen (hn : 0 < n) {R : Oracle} (K : Known n nl P E2 R) {g s} (hs : s.halted = false)
    (hb : (R g (dull (P.dead g).1 s)).bad = false) :
    (R g s).bad = false ∧ ∀ (a : St), tidy n a = a →
      seen n (P.dead g).2 a = seen n (P.dead g).2 (R g s) →
      Sim (answer n nl P R g s (getAt a.sc)) a := by
  have h1 := K.self g (dull (P.dead g).1 s) s hs (dull_idem _ _) hb
  have hb' : (R g s).bad = false := (seen_bad h1).symm.trans hb
  refine ⟨hb', fun a ht ha => ?_⟩
  unfold answer
  split
  · exact blend_sim ht (ha.trans h1.symm)
  · rename_i pre code hsum
    refine blend_sim ht (ha.trans ?_)
    cases hp : allHold (norm n nl s) pre with
    | true =>
      have h2 := K.sum g pre code hsum s hs hp hb'
      rw [h2]
      refine (mix_true ?_ ?_ ?_).symm
      · exact runList_good _ hn _ _ _ (norm_good n nl s)
      · have := congrArg St.out h2
        simp only [seen] at this
        rw [← this]; exact K.quiet g _ hsum s
      · exact ((seen_bad h2).symm.trans hb').trans hb.symm
    | false =>
      rw [← h1]
      exact (mix_false (K.lists g _ hb) (K.quiet g _ hsum _)).symm


theorem answer_self (hn : 0 < n) {R : Oracle} (K : Known n nl P E2 R) {g s}
    (hs : s.halted = false) (hb : (R g s).bad = false) :
    Sim (answer n nl P R g s (getAt (R g s).sc)) (R g s) :=
  have h := K.self g s (dull (P.dead g).1 s) hs (dull_idem _ _).symm hb
  (answer_seen hn K hs ((seen_bad h).symm.trans hb)).2 _ (K.tidy g s) rfl

/-- The reference's calls, answered by `wrap` with the reference's own junk. -/
theorem ref_wrap (hn : 0 < n) {R : Oracle} (K : Known n nl P E2 R) :
    Ref R (wrap n nl P R fun g s => getAt (R g s).sc) :=
  fun _ _ hs hb => answer_self hn K hs hb

theorem wrap_ref (hn : 0 < n) {R : Oracle} (K : Known n nl P E2 R) :
    Ref (wrap n nl P R fun g s => getAt (R g s).sc) R := by
  intro g s hs hb
  exact ((answer_seen hn K hs ((answer_bad R g s _).symm.trans hb)).2 _ (K.tidy g s) rfl).symm

/-- The candidate's calls, answered by `wrapC` with its own junk. -/
theorem wrapC_ref (hn : 0 < n) {R : Oracle} (K : Known n nl P E2 R) :
    Ref (wrapC n nl P R fun h s => getAt (limit n nl E2 h s).sc) (limit n nl E2) := by
  intro h s hs hb
  simp only [wrapC, demand, Bool.or_eq_false_iff, answer_bad, Bool.not_eq_false'] at hb
  obtain ⟨hb, hp⟩ := hb
  obtain ⟨hr, ha⟩ := answer_seen hn K hs hb
  have := ha (limit n nl E2 h s) (limit_tidy _ _ _ _ _) (K.con h s hs hp hr).symm
  refine Sim.symm ?_
  have he : wrapC n nl P R (fun h s => getAt (limit n nl E2 h s).sc) h s =
      answer n nl P R (P.con h).fn s (getAt (limit n nl E2 h s).sc) := by
    simp only [wrapC, demand, hp, Bool.not_true, Bool.or_false]
  rw [he]; exact this

/-- Unrolling changes nothing when the run terminates. -/
theorem ref_unf {d : Nat} {W : Oracle} (h : Ref (oracleN n nl E1 d) W) (u : String) (k : Nat) :
    Ref (oracleN n nl E1 d) (unf n nl E1 u k W) := by
  induction k with
  | zero => exact h
  | succ k ih =>
    intro g s hs hb
    simp only [unf]
    cases hu : u == g with
    | false => exact h g s hs hb
    | true =>
      cases d with
      | zero => simp [oracleN, lost] at hb
      | succ d => exact (((oracleN_succ n nl E1 d).trans ih).run hb).tidy n

/-- One obligation, applied to the two programs' own oracles. -/
theorem BodyRel.use (hn : 0 < n) {d : Nat} (K : Known n nl P E2 (oracleN n nl E1 d))
    {u k U pre a b} (h : BodyRel n nl P E1 u k U pre a b) (s : St)
    (hp : allHold (norm n nl s) pre = true)
    (hb : (runList (oracleN n nl E1 d) true a (norm n nl s)).bad = false) :
    seen n U (runList (oracleN n nl E1 d) true a (norm n nl s)) =
      seen n U (runList (limit n nl E2) true b (norm n nl s)) ∧
    (runList (limit n nl E2) true b (norm n nl s)).bad = false := by
  have h1 := (ref_unf (ref_wrap hn K) u k).run hb
  have h2 := h (oracleN n nl E1 d) (fun g s => getAt (oracleN n nl E1 d g s).sc)
    (fun h s => getAt (limit n nl E2 h s).sc) (getAt s.sc) (fun r => (getL s.ls r).len)
    (fun r => (getL s.ls r).has) (fun r => (getL s.ls r).val) hp (h1.bad.trans hb)
  have h3 := seen_of_hide h2
  have h4 := (seen_bad h3).symm.trans (h1.bad.trans hb)
  have h5 := (wrapC_ref hn K).run h4
  exact ⟨((seen_of_sim h1).symm.trans h3).trans (seen_of_sim h5).symm, h5.bad.trans h4⟩

theorem norm_congr {I : List Nat} {s t : St} (hs : s.halted = false) (h : dull I s = dull I t) :
    norm n nl t = mkSt n nl (entry fun k => bif memN I k then getAt t.sc k else getAt s.sc k)
      (fun r => (getL s.ls r).len) (fun r => (getL s.ls r).has) (fun r => (getL s.ls r).val) := by
  have hh : s.halted = t.halted := by have := congrArg St.halted h; exact this
  have hl : s.ls = t.ls := by have := congrArg St.ls h; exact this
  have hsc : maskSc false I 0 s.sc = maskSc false I 0 t.sc := by
    have := congrArg St.sc h
    simpa only [dull, ← hh, hs] using this
  have hf : (fun k => bif memN I k then getAt t.sc k else getAt s.sc k) = getAt t.sc := by
    funext k
    cases hk : memN I k with
    | true => rfl
    | false => exact getAt_of_mask _ _ _ 0 k hsc (by rw [Nat.zero_add]; exact hk)
  rw [hf, hl]; rfl

theorem known (hn : 0 < n) (ok : PlanOk n nl P E1 E2) (d : Nat) :
    Known n nl P E2 (oracleN n nl E1 d) := by
  induction d with
  | zero =>
    refine ⟨?_, ?_, ?_, oracleN_tidy n nl E1 0, ?_, ?_⟩
    · intro g s t _ _ hb; simp [oracleN, lost] at hb
    · intro h t _ _ hb; simp [oracleN, lost] at hb
    · intro g pre code _ t _ _ hb; simp [oracleN, lost] at hb
    · intro g s hb; simp [oracleN, lost] at hb
    · intro g x _ s; rfl
  | succ d K =>
    refine ⟨?_, ?_, ?_, oracleN_tidy n nl E1 (d + 1), ?_, ?_⟩
    · -- the reference against itself
      intro g s t hs hst hb
      by_cases hI : (P.dead g).1 = []
      · have : norm n nl s = norm n nl t := by
          have := norm_congr (n := n) (nl := nl) hs hst
          rw [this, hI]; rfl
        simp only [oracleN, this]
      · simp only [oracleN, seen_tidy]
        have hb' : (runList (oracleN n nl E1 d) true (E1 g) (norm n nl s)).bad = false := hb
        have h1 := (ref_wrap hn K).run hb'
        have h2 := ok.self g hI (oracleN n nl E1 d) (fun g s => getAt (oracleN n nl E1 d g s).sc)
          (fun g s => getAt (oracleN n nl E1 d g s).sc) (getAt s.sc) (getAt t.sc)
          (fun r => (getL s.ls r).len) (fun r => (getL s.ls r).has) (fun r => (getL s.ls r).val)
          (h1.bad.trans hb')
        rw [← norm_congr (n := n) (nl := nl) hs hst] at h2
        have h3 := seen_of_hide h2
        have h4 := (wrap_ref hn K).run ((seen_bad h3).symm.trans (h1.bad.trans hb'))
        exact ((seen_of_sim h1).symm.trans h3).trans (seen_of_sim h4).symm
    · intro h t ht hp hb
      obtain ⟨u, k, hr⟩ := ok.con h
      obtain ⟨h1, h2⟩ := hr.use hn K t hp hb
      simp only [oracleN, seen_tidy]
      rw [h1, seen_of_sim (limit_step ht h2), seen_tidy]
    · intro g pre code hg t ht hp hb
      obtain ⟨⟨u, k, hr⟩, hc, _⟩ := ok.sum g pre code hg
      obtain ⟨h1, _⟩ := hr.use hn K t hp hb
      simp only [oracleN, seen_tidy]
      rw [h1, runList_noCalls code true _ hc]
    · intro g s _
      exact (runList_good _ hn (E1 g) true _ (norm_good n nl s)).2
    · intro g x hg s
      obtain ⟨_, _, Q, hQ, hq⟩ := ok.sum g x.1 x.2 hg
      exact oracleN_quiet hQ (d + 1) g s hq

/-- Programs that call the two sides' functions. If the reference, with its
    calls unrolled or not, answered by any oracle that the plan allows, has
    a property together with the candidate, then so do the real runs. -/
theorem plan_sound (hn : 0 < n) (ok : PlanOk n nl P E1 E2) (ref cand : Cmds) (I : Init) (u : String)
    (k : Nat) (d : Nat)
    (hb : (run (oracleN n nl E1 d) n nl ref I).bad = false) :
    ∃ (O : Oracle) (J1 J2 : Junk),
      Sim (run (unf n nl E1 u k (wrap n nl P O J1)) n nl ref I) (run (oracleN n nl E1 d) n nl ref I) ∧
      ((run (wrapC n nl P O J2) n nl cand I).bad = false →
        ∃ d', ∀ d'', d' ≤ d'' →
          Sim (run (oracleN n nl E2 d'') n nl cand I) (run (wrapC n nl P O J2) n nl cand I)) := by
  have K := known hn ok d
  refine ⟨oracleN n nl E1 d, fun g s => getAt (oracleN n nl E1 d g s).sc,
    fun h s => getAt (limit n nl E2 h s).sc, (ref_unf (ref_wrap hn K) u k).run hb, fun h => ?_⟩
  have h1 := (wrapC_ref hn K).run h
  obtain ⟨d', h2⟩ := runList_cov (limit_cov n nl E2) cand true _ (h1.bad.trans h)
  exact ⟨d', fun d'' hd => (h2 d'' hd _ (Sim.rfl' _)).trans h1⟩

end
end Mcf
