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
    values of `U` (`SelfRel`, `view`).
  * `con h = ⟨g, pre⟩`: the candidate function `h` does what the reference
    function `g` does, when it is entered with `pre` holding. A call of `h`
    without `pre` sets `fail`, which must never happen: so `pre` is PROVED at
    every call, by the caller, and may be assumed in the body (`BodyRel`). By
    default `h` stands for the reference function of the same name, with no
    condition.
  * `sum g = some ⟨pre, code, rank⟩`: entered with `pre`, the reference
    function `g` ends like the straight-line program `code` (a closed form of
    a loop). Proved by induction: one iteration, then `code`, is `code`
    (`SumRel`); and it does end: slot `rank` decreases (`TermRel`).

  An obligation may also unroll the reference (`unf`): its calls of one
  function run that function's body, to a fixed depth.

  The theorem (`plan_fwd`, `plan_bwd`) covers endless loops: both sides have
  the same effects in the same order for as long as they run, one ends iff
  the other does (in the same state), and at every call the candidate makes,
  the scores and storage others can see are what they were at some call of
  the reference, at the same point among the effects.
-/
namespace Mcf

abbrev Dead := String → List Nat × List Nat
abbrev Pre := List (Bool × Cond)

structure Con where
  fn : String
  pre : Pre
  deriving Repr, DecidableEq

structure Sum where
  pre : Pre
  code : Cmds
  rank : Nat
  deriving DecidableEq

instance : Inhabited Sum := ⟨[], .nil, 0⟩

structure Plan where
  dead : Dead
  con : String → Con
  sum : String → Option Sum

/-- `P`, without its closed forms unless `on`. (An obligation may choose: a
    call that both sides make really can only be compared without.) -/
def Plan.cut (P : Plan) (on : Bool) : Plan := { P with sum := fun g => bif on then P.sum g else none }

/-- What a call may depend on. -/
def dull (I : List Nat) (s : St) : St := ⟨maskSc s.halted I 0 s.sc, s.ls, s.halted, [], false, false⟩

/-- The state a caller may depend on. -/
def view (n : Nat) (U : List Nat) (r : St) : St :=
  ⟨initSlots (fun k => bif memN U k then 0 else getAt r.sc k) 0 n, r.ls, false, [], false, false⟩

/-- `r`, with the slots of `U` given by `j`. -/
def blend (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) : St :=
  ⟨initSlots (fun k => bif memN U k then j k else getAt r.sc k) 0 n, r.ls, false, r.out, r.bad, false⟩

/-- `r` (finished, no effects) if `a`, else `o`. -/
def mix (n nl : Nat) (a : Bool) (r o : St) : St :=
  ⟨initSlots (fun k => bif a then getAt r.sc k else getAt o.sc k) 0 n,
   mkLs (fun i => bif a then (getL r.ls i).len else (getL o.ls i).len)
     (fun i j k => bif a then (getL r.ls i).has j k else (getL o.ls i).has j k)
     (fun i j k => bif a then (getL r.ls i).val j k else (getL o.ls i).val j k) 0 nl,
   false, o.out.map (fun e => (!a && e.1, e.2)), !a && o.bad, false⟩

/-- An oracle for code without calls. -/
def noO : Oracle := fun _ s => s

/-- A reference function's answer: `O`'s, or its closed form's; junk `j` in
    the dead slots. -/
def answer (n nl : Nat) (P : Plan) (O : Oracle) (g : String) (s : St) (j : Nat → Val) : St :=
  match P.sum g with
  | none => blend n (P.dead g).2 (O g (dull (P.dead g).1 s)) j
  | some σ =>
      blend n (P.dead g).2 (mix n nl (allHold (norm n nl s) σ.pre)
        (runList noO true σ.code (norm n nl s)) (O g (dull (P.dead g).1 s))) j

/-- Contents of the slots a call leaves arbitrary. -/
abbrev Junk := String → St → Nat → Val

/-- Calls of the reference. -/
def wrap (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) : Oracle :=
  fun g s => answer n nl P O g s (J g s)

/-- Calls of the reference, without closed forms. -/
def wrapN (n : Nat) (P : Plan) (O : Oracle) (J : Junk) : Oracle :=
  fun g s => blend n (P.dead g).2 (O g (dull (P.dead g).1 s)) (J g s)

/-- `r`, and `fail` unless `ok`. -/
def demand (ok : Bool) (r : St) : St := ⟨r.sc, r.ls, r.halted, r.out, r.bad, !ok⟩

/-- Calls of the candidate. (No closed forms: a call the candidate makes
    must really end.) -/
def wrapC (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) : Oracle :=
  fun h s => demand (allHold (norm n nl s) (P.con h).pre)
    (blend n (P.dead (P.con h).fn).2 (O (P.con h).fn (dull (P.dead (P.con h).fn).1 s)) (J h s))

/-- `W`, with calls of `u` unrolled `k` times. (A call that is gated off,
    `halted` on entry, runs nothing: its result is dropped anyway.) -/
def unf (n nl : Nat) (E : String → Cmds) (u : String) : Nat → Oracle → Oracle
  | 0, W => W
  | k + 1, W => fun g s =>
      bif u == g then tidy n (runList (unf n nl E u k W) (!s.halted) (E g) (norm n nl s)) else W g s

/-- For termination: calls of `g` end if entered with `pre` and a smaller
    `rank` (unsigned) than `v`; no other call does. -/
def guardO (n nl : Nat) (g : String) (pre : Pre) (rank : Nat) (v : Val) (O : Oracle) : Oracle :=
  fun g' s => ⟨(O g' s).sc, (O g' s).ls, false, [],
    !(g' == g && (allHold (norm n nl s) pre && BitVec.ult (getAt (norm n nl s).sc rank) v)), false⟩

/-! ### The obligations -/

/-- A run of the reference and one of the candidate, answered alike: the same
    log, cut off alike, and if not, the same final state outside `U`. -/
def Match (n : Nat) (U : List Nat) (r c : St) : Prop :=
  c.fail = false ∧ r.bad = c.bad ∧ live r.out = live c.out ∧ (r.bad = false → view n U r = view n U c)

/-- `SumRel`'s conclusion. -/
def Ends (n : Nat) (U : List Nat) (r c : St) : Prop := r.bad = false → view n U r = view n U c

/-- The reference body `a` (its calls of `u` unrolled `k` times) and the
    candidate body `b`, from the same state, which satisfies `pre`. -/
def BodyRel (n nl : Nat) (P : Plan) (on : Bool) (E : String → Cmds) (u : String) (k : Nat) (U : List Nat)
    (pre : Pre) (a b : Cmds) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val),
    allHold (mkSt n nl (entry sc) len0 ih iv) pre = true →
    Match n U (runList (unf n nl E u k (wrap n nl (P.cut on) O J1)) true a (mkSt n nl (entry sc) len0 ih iv))
      (runList (wrapC n nl P O J2) true b (mkSt n nl (entry sc) len0 ih iv))

/-- The reference body `a`, from two states that agree outside `I`. -/
def SelfRel (n nl : Nat) (P : Plan) (I U : List Nat) (a : Cmds) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc sc' len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val),
    Match n U (runList (wrapN n P O J1) true a (mkSt n nl (entry sc) len0 ih iv))
      (runList (wrapN n P O J2) true a
        (mkSt n nl (entry fun k => bif memN I k then sc' k else sc k) len0 ih iv))

/-- The reference body `a`, its own calls answered by the closed form, ends
    like the closed form. -/
def SumRel (n nl : Nat) (P : Plan) (E : String → Cmds) (u : String) (k : Nat) (U : List Nat)
    (pre : Pre) (a code : Cmds) : Prop :=
  ∀ (O : Oracle) (J1 : Junk) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val),
    allHold (mkSt n nl (entry sc) len0 ih iv) pre = true →
    Ends n U (runList (unf n nl E u k (wrap n nl P O J1)) true a (mkSt n nl (entry sc) len0 ih iv))
      (runList noO true code (mkSt n nl (entry sc) len0 ih iv))

/-- The reference body `a` of `g` calls only `g`, with a smaller `rank`. -/
def TermRel (n nl : Nat) (g : String) (pre : Pre) (rank : Nat) (a : Cmds) : Prop :=
  ∀ (O : Oracle) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool) (iv : Nat → Val → Nat → Val),
    allHold (mkSt n nl (entry sc) len0 ih iv) pre = true →
    (runList (guardO n nl g pre rank (getAt (mkSt n nl (entry sc) len0 ih iv).sc rank) O) true a
      (mkSt n nl (entry sc) len0 ih iv)).bad = false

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

/-! ### The three ways to compare logs -/

def isSnap (e : Bool × Ev) : Bool := match e.2 with | .snap _ _ => true | .eff _ _ => false

/-- The effects, without the snapshots. -/
def effs (o : Log) : Log := o.filter fun e => !isSnap e

theorem effs_append (a b) : effs (a ++ b) = effs a ++ effs b := by simp [effs]
theorem effs_snap (hid s) : effs [snapOf hid s] = [] := rfl

/-- `Skip a b`: `a` is `b` without some of its snapshots. -/
inductive Skip : Log → Log → Prop
  | nil : Skip [] []
  | same (e) {a b} : Skip a b → Skip (e :: a) (e :: b)
  | skip (e) {a b} : isSnap e = true → Skip a b → Skip a (e :: b)

theorem Skip.rfl' : ∀ a, Skip a a
  | [] => .nil
  | e :: a => .same e (Skip.rfl' a)

theorem Skip.trans {a b : Log} (h : Skip a b) {c} (h' : Skip b c) : Skip a c := by
  induction h' generalizing a with
  | nil => exact h
  | skip e k _ ih => exact .skip e k (ih h)
  | same e _ ih =>
    cases h with
    | same _ h => exact .same e (ih h)
    | skip _ k h => exact .skip e k (ih h)

theorem Skip.app {a b : Log} (h : Skip a b) {c d} (h' : Skip c d) : Skip (a ++ c) (b ++ d) := by
  induction h with
  | nil => exact h'
  | same e _ ih => exact .same e ih
  | skip e k _ ih => exact .skip e k ih

theorem Skip.split {x q : Log} : ∀ {p : Log}, Skip (p ++ x) q → ∃ q1 q2, q = q1 ++ q2 ∧ Skip p q1 := by
  intro p h
  generalize hy : p ++ x = y at h
  induction h generalizing p with
  | nil =>
    have : p = [] := by simp at hy; exact hy.1
    exact ⟨[], [], rfl, this ▸ .nil⟩
  | same e _ ih =>
    cases p with
    | nil => exact ⟨[], _, rfl, .nil⟩
    | cons e' p =>
      simp only [List.cons_append, List.cons.injEq] at hy
      obtain ⟨q1, q2, rfl, k⟩ := ih hy.2
      exact ⟨e :: q1, q2, rfl, hy.1 ▸ .same _ k⟩
  | skip e k _ ih =>
    obtain ⟨q1, q2, rfl, k'⟩ := ih hy
    exact ⟨e :: q1, q2, rfl, .skip e k k'⟩

theorem Skip.snaps : ∀ {a : Log}, effs a = [] → Skip [] a
  | [], _ => .nil
  | e :: a, h => by
    cases he : isSnap e with
    | false => simp [effs, he] at h
    | true => exact .skip e he (Skip.snaps (by simpa [effs, he] using h))

/-- Equal logs. -/
def RS : LogRel where
  F a b := a = b
  P a b := a <+: b
  refl _ := rfl
  trans h h' := h.trans h'
  app h h' := by rw [h, h']
  fp h := h ▸ List.prefix_refl _
  appP h h' := by rw [h]; exact (List.prefix_append_right_inj _).2 h'
  ext x h := h.trans (List.prefix_append _ x)
  transP h h' := h.trans h'

/-- Equal effects. -/
def RE : LogRel where
  F a b := effs a = effs b
  P a b := effs a <+: effs b
  refl _ := rfl
  trans h h' := h.trans h'
  app h h' := by rw [effs_append, effs_append, h, h']
  fp h := h ▸ List.prefix_refl _
  appP h h' := by rw [effs_append, effs_append, h]; exact (List.prefix_append_right_inj _).2 h'
  ext x h := by rw [effs_append]; exact h.trans (List.prefix_append _ _)
  transP h h' := h.trans h'

/-- The left log is the right one without some snapshots. -/
def RM : LogRel where
  F := Skip
  P a b := ∃ p x, b = p ++ x ∧ Skip a p
  refl := Skip.rfl'
  trans h h' := h.trans h'
  app h h' := h.app h'
  fp h := ⟨_, [], (List.append_nil _).symm, h⟩
  appP h h' := by
    obtain ⟨p, x, rfl, k⟩ := h'
    exact ⟨_ ++ p, x, (List.append_assoc _ _ _).symm, h.app k⟩
  ext y h := by
    obtain ⟨p, x, rfl, k⟩ := h
    exact ⟨p, x ++ y, List.append_assoc _ _ _, k⟩
  transP h h' := by
    obtain ⟨p, x, rfl, k⟩ := h
    obtain ⟨q, y, rfl, k'⟩ := h'
    obtain ⟨q1, q2, rfl, k2⟩ := k'.split
    exact ⟨q1, q2 ++ y, List.append_assoc _ _ _, k.trans k2⟩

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

/-! ### The same body on both sides -/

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
def strict (P : Plan) (g : String) : Bool :=
  (P.dead g).2.isEmpty && P.con g == ⟨g, []⟩

/-- The same body on both sides, calling only such functions. -/
theorem bodyRel_self {n nl : Nat} {P : Plan} {E : String → Cmds} {u : String} {U : List Nat} {pre : Pre}
    {a : Cmds} (h : callsAllL false (strict P) a = true) : BodyRel n nl P false E u 0 U pre a a := by
  intro O J1 J2 sc len0 ih iv _
  have e : ∀ g, strict P g = true → wrap n nl (P.cut false) O J1 g = wrapC n nl P O J2 g := by
    intro g hg
    simp only [strict, Bool.and_eq_true, List.isEmpty_iff, beq_iff_eq] at hg
    funext s
    simp only [wrap, wrapC, hg.2, allHold, demand, answer, Plan.cut, hg.1, Bool.cond_false]
    simp [blend]
  simp only [unf]
  rw [← runList_congr e a true _ h]
  exact ⟨runList_nofail (fun g s => by simp only [wrap, answer]; split <;> rfl) _ _ _ rfl, rfl, rfl, fun _ => rfl⟩

/-- Below, comparing states outside `U`. -/
def LeqU (R : LogRel) (n : Nat) (U : List Nat) (a b : St) : Prop :=
  (a.bad = false → b.bad = false ∧ view n U a = view n U b ∧ R.F (live a.out) (live b.out)) ∧
  (a.bad = true → R.P (live a.out) (live b.out))

theorem view_withOut (n U) (s : St) (o) : view n U (s.withOut o) = view n U s := rfl

theorem Leq.toU {R n U} {a b : St} (h : Leq R a b) : LeqU R n U a b := by
  refine ⟨fun k => ?_, h.2⟩
  have e := h.1 k
  refine ⟨e.bad.symm.trans k, ?_, e.log⟩
  obtain ⟨o, rfl, _⟩ := e; rfl

theorem LeqU.log {R n U} {a b : St} (h : LeqU R n U a b) : R.P (live a.out) (live b.out) := by
  cases k : a.bad with
  | false => exact R.fp (h.1 k).2.2
  | true => exact h.2 k

theorem LeqU.trans {R n U} {a b c : St} (h : LeqU R n U a b) (h' : LeqU R n U b c) : LeqU R n U a c := by
  refine ⟨fun k => ?_, fun _ => R.transP h.log h'.log⟩
  obtain ⟨k1, k2, k3⟩ := h.1 k
  obtain ⟨l1, l2, l3⟩ := h'.1 k1
  exact ⟨l1, k2.trans l2, R.trans k3 l3⟩

theorem Match.leqU {R : LogRel} {n U} {r c : St} (h : Match n U r c) : LeqU R n U r c :=
  ⟨fun k => ⟨h.2.1.symm.trans k, h.2.2.2 k, h.2.2.1 ▸ R.refl _⟩, fun _ => h.2.2.1 ▸ R.fp (R.refl _)⟩

theorem Match.leqU' {R : LogRel} {n U} {r c : St} (h : Match n U r c) : LeqU R n U c r :=
  ⟨fun k => ⟨h.2.1.trans k, (h.2.2.2 (h.2.1.trans k)).symm, h.2.2.1 ▸ R.refl _⟩,
    fun _ => h.2.2.1 ▸ R.fp (R.refl _)⟩

/-- Exact comparison implies the others. -/
theorem LeqU.ofS {R : LogRel} {n U} {a b : St} (h : LeqU RS n U a b) : LeqU R n U a b := by
  refine ⟨fun k => ?_, fun k => ?_⟩
  · obtain ⟨k1, k2, k3⟩ := h.1 k
    have k3 : live a.out = live b.out := k3
    exact ⟨k1, k2, k3 ▸ R.refl _⟩
  · obtain ⟨x, e⟩ : live a.out <+: live b.out := h.2 k
    rw [← e]; exact R.ext x (R.fp (R.refl _))

theorem view_tidy (n U) (r : St) : view n U (tidy n r) = view n U r := by
  simp only [view, tidy]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem LeqU.tidyL {R n U} {a b : St} (h : LeqU R n U a b) : LeqU R n U (tidy n a) b :=
  ⟨fun k => by rw [view_tidy]; exact h.1 k, h.2⟩
theorem LeqU.tidyR {R n U} {a b : St} (h : LeqU R n U a b) : LeqU R n U a (tidy n b) :=
  ⟨fun k => by rw [view_tidy]; exact h.1 k, h.2⟩

theorem view_logged (n U hid) (r s : St) : view n U (r.logged hid s) = view n U r := rfl

theorem LeqU.logged {R n U hid} {a b s : St} (h : LeqU R n U a b) :
    LeqU R n U (a.logged hid s) (b.logged hid s) := by
  refine ⟨fun k => ?_, fun k => ?_⟩
  · obtain ⟨k1, k2, k3⟩ := h.1 k
    exact ⟨k1, k2, by rw [live_logged, live_logged]; exact R.app (R.refl _) k3⟩
  · rw [live_logged, live_logged]; exact R.appP (R.refl _) (h.2 k)

/-- A snapshot of the reference's may be forgotten. -/
theorem Leq.unlogE {hid} {a b s : St} (h : Leq RE a b) : Leq RE (a.logged hid s) b := by
  refine ⟨fun k => ?_, fun k => ?_⟩
  · obtain ⟨o, rfl, e⟩ := h.1 k
    refine ⟨snapOf hid s :: o, rfl, ?_⟩
    show effs (live ([snapOf hid s] ++ o)) = _
    rw [live_append, effs_append]; exact e
  · show effs (live (a.logged hid s).out) <+: _
    rw [live_logged, effs_append]; exact h.2 k

theorem Leq.unlogM {hid} {a b s : St} (h : Leq RM a b) : Leq RM a (b.logged hid s) := by
  refine ⟨fun k => ?_, fun k => ?_⟩
  · obtain ⟨o, rfl, e⟩ := h.1 k
    exact ⟨o, rfl, by rw [live_logged]; exact .skip _ rfl e⟩
  · obtain ⟨p, x, e, k'⟩ := h.2 k
    rw [live_logged, e]
    exact ⟨snapOf hid s :: p, x, rfl, .skip _ rfl k'⟩

theorem tidy_tidy (n : Nat) (r : St) : tidy n (tidy n r) = tidy n r := by
  simp only [tidy]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

/-- Two results equal outside `U`, with the same slots in `U`. -/
theorem eqv_of_view {R : LogRel} {n U} {a b : St} (ha : tidy n a = a) (hb : tidy n b = b)
    (hv : view n U a = view n U b) (hd : ∀ k, memN U k = true → getAt a.sc k = getAt b.sc k)
    (hc : a.bad = b.bad) (hl : R.F (live a.out) (live b.out)) : Eqv R a b := by
  refine ⟨a.out, ?_, hl⟩
  have h1 : initSlots (fun k => bif memN U k then 0 else getAt a.sc k) 0 n =
      initSlots (fun k => bif memN U k then 0 else getAt b.sc k) 0 n := congrArg St.sc hv
  have h2 : a.ls = b.ls := by have := congrArg St.ls hv; exact this
  rw [← ha, ← hb]
  simp only [St.withOut, tidy, h2, hc]
  congr 1
  refine initSlots_congr 0 n fun k hk => ?_
  have h4 := congrArg (getAt · k) h1
  simp only [getAt_initSlots _ 0 n k (by omega : k < n), Nat.zero_add] at h4
  simp only [Nat.zero_add] at hk
  cases hm : memN U k with
  | true => exact hd k hm
  | false => simpa [hm] using h4

theorem tidy_blend (n U r j) : tidy n (blend n U r j) = blend n U r j := by
  simp only [tidy, blend]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem view_blend (n U r j) : view n U (blend n U r j) = view n U r := by
  simp only [view, blend]
  congr 1
  refine initSlots_congr 0 n fun k hk => ?_
  rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]
  cases memN U k <;> rfl

theorem getAt_blend {n U r j k} (hk : k < n) (hm : memN U k = true) :
    getAt (blend n U r j).sc k = j k := by
  simp only [blend]; rw [getAt_initSlots _ 0 n k hk, Nat.zero_add, hm]; rfl

theorem getAt_big {n : Nat} {a : St} (h : tidy n a = a) {k} (hk : ¬ k < n) (b : St) (h' : tidy n b = b) :
    getAt a.sc k = getAt b.sc k := by
  have key : ∀ (f : Nat → Val) (n i k : Nat), n ≤ k → getAt (initSlots f i n) k = getAt [] k := by
    intro f n
    induction n with
    | zero => intro i k _; rfl
    | succ n ih =>
      intro i k hk
      cases k with
      | zero => omega
      | succ k =>
        simp only [initSlots, getAt]
        rw [ih (i + 1) k (by omega)]
        cases k <;> rfl
  rw [← h, ← h']
  simp only [tidy]
  rw [key _ n 0 k (by omega), key _ n 0 k (by omega)]

/-- `blend`s below or above a real result, given its own dead slots. -/
theorem blend_eqv {R : LogRel} {n U} {a r : St} {j} (ha : tidy n a = a) (hv : view n U a = view n U r)
    (hj : ∀ k, memN U k = true → j k = getAt a.sc k) (hb : a.bad = r.bad)
    (hl : R.F (live a.out) (live r.out)) : Eqv R a (blend n U r j) := by
  refine eqv_of_view ha (tidy_blend _ _ _ _) (hv.trans (view_blend _ _ _ _).symm) (fun k hm => ?_) hb hl
  by_cases hk : k < n
  · rw [getAt_blend hk hm, hj k hm]
  · exact getAt_big ha hk _ (tidy_blend _ _ _ _)

theorem blend_eqv' {R : LogRel} {n U} {a r : St} {j} (ha : tidy n a = a) (hv : view n U r = view n U a)
    (hj : ∀ k, memN U k = true → j k = getAt a.sc k) (hb : r.bad = a.bad)
    (hl : R.F (live r.out) (live a.out)) : Eqv R (blend n U r j) a := by
  refine eqv_of_view (tidy_blend _ _ _ _) ha ((view_blend _ _ _ _).trans hv) (fun k hm => ?_) hb hl
  by_cases hk : k < n
  · rw [getAt_blend hk hm, hj k hm]
  · exact getAt_big (tidy_blend _ _ _ _) hk _ ha

theorem oracleN_tidy (n nl : Nat) (hid) (E : String → Cmds) (d : Nat) (g s) :
    tidy n (oracleN n nl hid E d g s) = oracleN n nl hid E d g s := by
  cases d with
  | zero =>
    simp only [oracleN, tidy, lost, St.logged]
    congr 1
    exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega)]
  | succ d =>
    have := tidy_tidy n (runList (oracleN n nl hid E d) true (E g) (norm n nl s))
    simp only [oracleN, St.logged]
    simp only [tidy] at this ⊢
    simp only [St.mk.injEq] at this ⊢
    exact ⟨this.1, trivial, trivial, trivial, trivial, trivial⟩

theorem run_nofail (n nl : Nat) (hid) (E : String → Cmds) (d : Nat) (cs pc s) (h : s.fail = false) :
    (runList (oracleN n nl hid E d) pc cs s).fail = false :=
  runList_nofail (oracleN_nofail _ _ _ _ _) _ _ _ h

/-- A result that no larger depth changes. -/
theorem oracleN_stable {n nl hid} {E : String → Cmds} {d d' g s} (hs : s.halted = false) (h : d ≤ d')
    (hb : (oracleN n nl hid E d g s).bad = false) :
    Eqv RS (oracleN n nl hid E d g s) (oracleN n nl hid E d' g s) :=
  (oracleN_mono n nl hid E h g s hs (oracleN_nofail _ _ _ _ _ _ _) (oracleN_nofail _ _ _ _ _ _ _)).1 hb

open Classical in
/-- The slots a call that ends leaves. -/
noncomputable def ends (n nl : Nat) (hid : List Nat) (E : String → Cmds) : Junk := fun g s =>
  if h : ∃ d, (oracleN n nl hid E d g s).bad = false then getAt (oracleN n nl hid E h.choose g s).sc
  else fun _ => 0

theorem ends_eq {n nl hid} {E : String → Cmds} {d g s} (hs : s.halted = false)
    (hb : (oracleN n nl hid E d g s).bad = false) :
    ends n nl hid E g s = getAt (oracleN n nl hid E d g s).sc := by
  have h : ∃ d, (oracleN n nl hid E d g s).bad = false := ⟨d, hb⟩
  simp only [ends, dite_eq_left h]
  rcases Nat.le_total d h.choose with k | k
  · obtain ⟨o, e, _⟩ := oracleN_stable hs k hb
    rw [e]; rfl
  · obtain ⟨o, e, _⟩ := oracleN_stable hs k h.choose_spec
    rw [e]; rfl

theorem good_mk {n nl : Nat} {s : St} (h : Good n nl s) :
    mkLs (fun i => (getL s.ls i).len) (fun i => (getL s.ls i).has) (fun i => (getL s.ls i).val) 0 nl = s.ls := by
  have := mkLs_getL [] s.ls
  rwa [List.nil_append, List.length_nil, h.2] at this

theorem view_mix_true {n nl U} {r o : St} (h : r.ls.length = nl) :
    view n U (mix n nl true r o) = view n U r := by
  have := mkLs_getL [] r.ls
  rw [List.nil_append, List.length_nil, h] at this
  simp only [view, mix, Bool.cond_true, this]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem view_mix_false {n nl U} {r o : St} (h : o.ls.length = nl) :
    view n U (mix n nl false r o) = view n U o := by
  have := mkLs_getL [] o.ls
  rw [List.nil_append, List.length_nil, h] at this
  simp only [view, mix, Bool.cond_false, this]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem live_mix_true (n nl r o) : live (mix n nl true r o).out = [] := by
  have := live_map false o.out; simpa [mix] using this
theorem live_mix_false (n nl r o) : live (mix n nl false r o).out = live o.out := by
  simp [mix]

/-! ### Effects of quiet functions -/

mutual
theorem step_quiet {O : Oracle} {Q : String → Bool} (H : ∀ g s, Q g = true → effs (live (O g s).out) = []) :
    ∀ (c : Cmd) (pc : Bool) (s : St), callsAll true Q c = true →
      effs (live (step O pc c s).st.out) = effs (live s.out)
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
        (congrArg (effs <| live ·) (bindArgs_keep pc s binds s).1)
      cases tl <;> simp only [step] <;> exact h'
  | .rcall g tl _, pc, s, h => by
      simp only [callsAll] at h
      cases tl <;> simp only [step, St.keepRet, St.sel, live_append, live_map, effs_append] <;>
        cases (pc && !s.bad) <;> simp [H g _ h] <;> rfl
theorem runList_quiet {O : Oracle} {Q : String → Bool} (H : ∀ g s, Q g = true → effs (live (O g s).out) = []) :
    ∀ (cs : Cmds) (pc : Bool) (s : St), callsAllL true Q cs = true →
      effs (live (runList O pc cs s).out) = effs (live s.out)
  | .nil, _, _, _ => by simp only [runList]
  | .cons c cs, pc, s, h => by
      simp only [callsAllL, Bool.and_eq_true] at h
      simp only [runList]
      rw [runList_quiet H cs pc _ h.2, step_quiet H c _ s h.1]
end

theorem oracleN_quiet {n nl : Nat} {hid} {E : String → Cmds} {Q : String → Bool} (h : Quiet E Q) (d : Nat) :
    ∀ g s, Q g = true → effs (live (oracleN n nl hid E d g s).out) = [] := by
  induction d with
  | zero => intro g s _; simp only [oracleN, live_logged, effs_append]; rfl
  | succ d ih =>
    intro g s hg
    simp only [oracleN, live_logged, effs_append]
    have := runList_quiet ih (E g) true (norm n nl s) (h g hg)
    exact this

/-! ### Soundness -/

/-- What a plan says of the reference alone. -/
structure RefOk (n nl : Nat) (hid : List Nat) (P : Plan) (E1 : String → Cmds) : Prop where
  scr : ∀ g k, memN (P.dead g).1 k = true → memN hid k = true
  self : ∀ g, (P.dead g).1 ≠ [] → SelfRel n nl P (P.dead g).1 (P.dead g).2 (E1 g)
  sum : ∀ g σ, P.sum g = some σ →
    (∃ u k, SumRel n nl P E1 u k (P.dead g).2 σ.pre (E1 g) σ.code) ∧
    TermRel n nl g σ.pre σ.rank (E1 g) ∧
    ∃ Q, Quiet E1 Q ∧ Q g = true

/-- All obligations of a plan. -/
structure PlanOk (n nl : Nat) (hid : List Nat) (P : Plan) (E1 E2 : String → Cmds) : Prop
    extends RefOk n nl hid P E1 where
  con : ∀ h, ∃ on u k, BodyRel n nl P on E1 u k (P.dead (P.con h).fn).2 (P.con h).pre
    (E1 (P.con h).fn) (E2 h)

theorem RefOk.cut {n nl hid P E1} (h : RefOk n nl hid P E1) (on : Bool) : RefOk n nl hid (P.cut on) E1 := by
  cases on with
  | true => exact h
  | false => exact ⟨h.scr, h.self, fun g σ hg => by simp [Plan.cut] at hg⟩

section
variable {n nl : Nat} {hid : List Nat} {P : Plan} {E1 E2 : String → Cmds}

theorem oracleN_lists (hn : 0 < n) {E : String → Cmds} {d g s} (hb : (oracleN n nl hid E d g s).bad = false) :
    (oracleN n nl hid E d g s).ls.length = nl := by
  cases d with
  | zero => simp [oracleN, lost, St.logged] at hb
  | succ d => exact (runList_good _ hn (E g) true _ (norm_good n nl s)).2

theorem maskSc_sub {I J : List Nat} (hs : ∀ k, memN I k = true → memN J k = true) :
    ∀ (i : Nat) (l l' : List Val), maskSc false I i l = maskSc false I i l' →
      maskSc false J i l = maskSc false J i l'
  | _, [], [], _ => rfl
  | _, [], _ :: _, h => by simp at h
  | _, _ :: _, [], h => by simp at h
  | i, v :: vs, w :: ws, h => by
      simp only [maskSc, List.cons.injEq, Bool.false_or] at h ⊢
      refine ⟨?_, maskSc_sub hs (i + 1) vs ws h.2⟩
      cases hj : memN J i with
      | true => rfl
      | false =>
        have hi : memN I i = false := by
          cases hi : memN I i with
          | false => rfl
          | true => rw [hs i hi] at hj; cases hj
        simpa [hi] using h.1

theorem snap_dull (ok : ∀ g k, memN (P.dead g).1 k = true → memN hid k = true) {g : String} {s t : St}
    (hs : s.halted = false) (h : dull (P.dead g).1 s = dull (P.dead g).1 t) :
    snapOf hid s = snapOf hid t := by
  have hh : s.halted = t.halted := by have := congrArg St.halted h; exact this
  have hl : s.ls = t.ls := by have := congrArg St.ls h; exact this
  have hsc : maskSc false (P.dead g).1 0 s.sc = maskSc false (P.dead g).1 0 t.sc := by
    have := congrArg St.sc h
    simpa only [dull, ← hh, hs] using this
  simp only [snapOf, hl, maskSc_sub (ok g) 0 _ _ hsc]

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

theorem wrapN_nofail (O : Oracle) (J : Junk) : NoFail (wrapN n P O J) := fun _ _ => rfl
theorem wrap_nofail (O : Oracle) (J : Junk) : NoFail (wrap n nl P O J) := fun g s => by
  simp only [wrap, answer]; split <;> rfl
theorem unf_nofail {W : Oracle} (h : NoFail W) (E : String → Cmds) (u : String) (k : Nat) :
    NoFail (unf n nl E u k W) := fun g s => by
  cases k with
  | zero => exact h g s
  | succ k => simp only [unf]; cases u == g <;> first | exact h g s | rfl

/-- What a call does depends only on `dull`. -/
def Self (n : Nat) (P : Plan) (R : Oracle) : Prop :=
  ∀ g s t, s.halted = false → dull (P.dead g).1 s = dull (P.dead g).1 t →
    LeqU RS n (P.dead g).2 (R g s) (R g t)

theorem dull_halted (I) (s : St) : (dull I s).halted = s.halted := rfl

theorem self_all (hn : 0 < n) (ok : RefOk n nl hid P E1) (d : Nat) :
    Self n P (oracleN n nl hid E1 d) := by
  have _ := hn
  induction d with
  | zero =>
    intro g s t hs h
    refine ⟨fun k => by simp [oracleN, lost, St.logged] at k, fun _ => ?_⟩
    simp only [oracleN, live_logged, snap_dull ok.scr hs h]
    exact List.prefix_refl _
  | succ d K =>
    intro g s t hs h
    have hst := snap_dull ok.scr hs h
    by_cases hI : (P.dead g).1 = []
    · have : norm n nl s = norm n nl t := by
        rw [norm_congr (n := n) (nl := nl) hs h, hI]; rfl
      simp only [oracleN, this, St.logged, hst]
      exact ⟨fun k => ⟨k, rfl, rfl⟩, fun _ => List.prefix_refl _⟩
    · let J : Junk := fun g s => getAt (oracleN n nl hid E1 d g s).sc
      have W1 : Ref RS (oracleN n nl hid E1 d) (wrapN n P (oracleN n nl hid E1 d) J) := by
        intro g s hs _ _
        have k := K g s (dull (P.dead g).1 s) hs (dull_idem _ _).symm
        exact ⟨fun hb => have k := k.1 hb
          blend_eqv (oracleN_tidy _ _ _ _ _ _ _) k.2.1 (fun _ _ => rfl) (hb.trans k.1.symm) k.2.2, k.2⟩
      have W2 : Ref RS (wrapN n P (oracleN n nl hid E1 d) J) (oracleN n nl hid E1 d) := by
        intro g s hs _ _
        have k := K g (dull (P.dead g).1 s) s hs (dull_idem _ _)
        exact ⟨fun hb => have k := k.1 hb
          blend_eqv' (oracleN_tidy _ _ _ _ _ _ _) k.2.1 (fun _ _ => rfl) (Eq.trans hb k.1.symm) k.2.2, k.2⟩
      have M := ok.self g hI (oracleN n nl hid E1 d) J J (getAt s.sc) (getAt t.sc)
        (fun r => (getL s.ls r).len) (fun r => (getL s.ls r).has) (fun r => (getL s.ls r).val)
      rw [← norm_congr (n := n) (nl := nl) hs h] at M
      have k1 := W1.run (cs := E1 g) (pc := true) (s := norm n nl s) (run_nofail _ _ _ _ _ _ _ _ rfl)
        (runList_nofail (wrapN_nofail _ _) _ _ _ rfl)
      have k2 := W2.run (cs := E1 g) (pc := true) (s := norm n nl t)
        (runList_nofail (wrapN_nofail _ _) _ _ _ rfl) (run_nofail _ _ _ _ _ _ _ _ rfl)
      have k3 := ((k1.toU (U := (P.dead g).2)).trans M.leqU).trans k2.toU
      have k4 := (k3.tidyL.tidyR).logged (hid := hid) (s := t)
      simp only [oracleN]
      have e : ∀ r : St, r.logged hid s = r.logged hid t := fun r => by simp only [St.logged, hst]
      rw [e]; exact k4

/-- With a closed form's condition, a call that ends has its result. -/
def SumAt (n nl : Nat) (P : Plan) (R : Oracle) : Prop :=
  ∀ g σ, P.sum g = some σ → ∀ t, t.halted = false → allHold (norm n nl t) σ.pre = true →
    (R g t).bad = false →
    view n (P.dead g).2 (R g t) = view n (P.dead g).2 (runList noO true σ.code (norm n nl t))

theorem quiet_all (ok : RefOk n nl hid P E1) {g σ} (h : P.sum g = some σ) (d s) :
    effs (live (oracleN n nl hid E1 d g s).out) = [] := by
  obtain ⟨_, _, Q, hQ, hq⟩ := ok.sum g σ h
  exact oracleN_quiet hQ d g s hq

/-- The reference's calls are answered by `wrap`. -/
theorem up (hn : 0 < n) (ok : RefOk n nl hid P E1) {d : Nat} (S : SumAt n nl P (oracleN n nl hid E1 d)) :
    Ref RE (oracleN n nl hid E1 d) (wrap n nl P (oracleN n nl hid E1 d) (ends n nl hid E1)) := by
  intro g s hs _ _
  have k := (self_all hn ok d g s (dull (P.dead g).1 s) hs (dull_idem _ _).symm).ofS (R := RE)
  have hj := fun hb => ends_eq (n := n) (nl := nl) (hid := hid) (E := E1) (d := d) (g := g) hs hb
  simp only [wrap, answer]
  split
  · exact ⟨fun hb => have k := k.1 hb
      blend_eqv (oracleN_tidy _ _ _ _ _ _ _) k.2.1 (fun _ _ => by rw [hj hb]) (hb.trans k.1.symm) k.2.2, k.2⟩
  · rename_i σ hσ
    have hq := quiet_all ok hσ d s
    cases hp : allHold (norm n nl s) σ.pre with
    | false =>
      refine ⟨fun hb => ?_, fun hb => ?_⟩
      · have k := k.1 hb
        refine blend_eqv (oracleN_tidy _ _ _ _ _ _ _)
          (k.2.1.trans (view_mix_false (oracleN_lists hn k.1)).symm) (fun _ _ => by rw [hj hb])
          (hb.trans k.1.symm) ?_
        rw [live_mix_false]; exact k.2.2
      · show RE.P _ (live (mix n nl false (runList noO true σ.code (norm n nl s)) (oracleN n nl hid E1 d g (dull (P.dead g).1 s))).out)
        rw [live_mix_false]; exact k.2 hb
    | true =>
      refine ⟨fun hb => ?_, fun hb => ?_⟩
      · refine blend_eqv (oracleN_tidy _ _ _ _ _ _ _) ?_ (fun _ _ => by rw [hj hb]) hb ?_
        · rw [view_mix_true ((runList_good _ hn _ _ _ (norm_good n nl s)).2)]
          exact S g σ hσ s hs hp hb
        · rw [live_mix_true]; exact hq
      · show effs _ <+: _
        rw [hq]; exact List.nil_prefix

theorem unf_up {d : Nat} {W : Oracle} (hW : NoFail W) (h : Ref RE (oracleN n nl hid E1 d) W) (u : String) (k : Nat) :
    Ref RE (oracleN n nl hid E1 d) (unf n nl E1 u k W) := by
  induction k with
  | zero => exact h
  | succ k ih =>
    intro g s hs a b
    simp only [unf, hs, Bool.not_false] at b ⊢
    cases hu : u == g with
    | false => rw [hu] at b; exact h g s hs a b
    | true =>
      cases d with
      | zero =>
        refine ⟨fun k => by simp [oracleN, lost, St.logged] at k, fun _ => ?_⟩
        show effs _ <+: _
        simp only [oracleN, live_logged, effs_append]
        exact List.nil_prefix
      | succ d =>
        have r : Ref RE (oracleN n nl hid E1 d) (unf n nl E1 u k W) := fun g s hs a b =>
          (oracleN_succ n nl hid E1 d g s hs a (oracleN_nofail _ _ _ _ _ _ _)).trans
            (ih g s hs (oracleN_nofail _ _ _ _ _ _ _) b)
        exact ((r.run (run_nofail _ _ _ _ _ _ _ _ rfl)
          (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl)).tidy n).unlogE

theorem sum_all (hn : 0 < n) (ok : RefOk n nl hid P E1) (d : Nat) :
    SumAt n nl P (oracleN n nl hid E1 d) := by
  induction d with
  | zero => intro g σ _ t _ _ hb; simp [oracleN, lost, St.logged] at hb
  | succ d S =>
    intro g σ hσ t _ hp hb
    obtain ⟨⟨u, k, hr⟩, _, _⟩ := ok.sum g σ hσ
    have hW := wrap_nofail (n := n) (nl := nl) (P := P) (oracleN n nl hid E1 d) (ends n nl hid E1)
    have hb' : (runList (oracleN n nl hid E1 d) true (E1 g) (norm n nl t)).bad = false := hb
    have e := ((unf_up hW (up hn ok S) u k).run (cs := E1 g) (pc := true) (s := norm n nl t)
      (run_nofail _ _ _ _ _ _ _ _ rfl) (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl)).1 hb'
    have := hr (oracleN n nl hid E1 d) (ends n nl hid E1) (getAt t.sc) (fun r => (getL t.ls r).len)
      (fun r => (getL t.ls r).has) (fun r => (getL t.ls r).val) hp (e.bad.symm.trans hb')
    show view n _ (tidy n _) = _
    rw [view_tidy]
    refine Eq.trans ?_ this
    obtain ⟨o, e, _⟩ := e
    rw [e]; rfl

/-- With a closed form's condition, a call ends. -/
theorem term_all (ok : RefOk n nl hid P E1) {g σ} (hσ : P.sum g = some σ) :
    ∀ (m : Nat) (t : St), (getAt (norm n nl t).sc σ.rank).toNat = m → t.halted = false →
      allHold (norm n nl t) σ.pre = true → ∃ d, (oracleN n nl hid E1 d g t).bad = false := by
  intro m
  induction m using Nat.strongRecOn with
  | _ m IH =>
    intro t hm _ hp
    obtain ⟨_, hT, _⟩ := ok.sum g σ hσ
    let L : Oracle := fun g s => open Classical in
      if h : ∃ d, (oracleN n nl hid E1 d g s).bad = false then oracleN n nl hid E1 h.choose g s else s
    have hc := hT L (getAt t.sc) (fun r => (getL t.ls r).len) (fun r => (getL t.ls r).has)
      (fun r => (getL t.ls r).val) hp
    have C : Cov RE (oracleN n nl hid E1) (guardO n nl g σ.pre σ.rank (getAt (norm n nl t).sc σ.rank) L) := by
      intro g' s hs _
      cases hq : (g' == g && (allHold (norm n nl s) σ.pre &&
          BitVec.ult (getAt (norm n nl s).sc σ.rank) (getAt (norm n nl t).sc σ.rank))) with
      | false =>
        refine ⟨0, fun _ _ _ => ⟨fun k => ?_, fun _ => List.nil_prefix⟩⟩
        simp only [guardO, hq, Bool.not_false] at k; cases k
      | true =>
        simp only [Bool.and_eq_true, beq_iff_eq] at hq
        obtain ⟨rfl, hq1, hq2⟩ := hq
        have h := IH _ (by rw [← hm]; simpa [BitVec.ult] using hq2) s rfl hs hq1
        have hL : L g' s = oracleN n nl hid E1 h.choose g' s := dite_eq_left h
        refine ⟨h.choose, fun d' hd _ => ⟨fun _ => ?_, fun _ => List.nil_prefix⟩⟩
        obtain ⟨o, e, _⟩ := oracleN_stable hs hd h.choose_spec
        have hh : (oracleN n nl hid E1 d' g' s).halted = false := by cases d' <;> rfl
        have hb : (oracleN n nl hid E1 d' g' s).bad = false := by
          have := congrArg St.bad e; exact Eq.trans this.symm h.choose_spec
        have hf := oracleN_nofail n nl hid E1 d' g' s
        refine ⟨[], ?_, (quiet_all ok hσ d' s).symm⟩
        simp only [guardO, hL, hq1, hq2, beq_self_eq_true, Bool.and_self, Bool.not_true, e]
        generalize oracleN n nl hid E1 d' g' s = r at hh hb hf ⊢
        obtain ⟨_, _, _, _, _, _⟩ := r
        simp only [St.withOut] at hh hb hf ⊢
        rw [hh, hb, hf]
    have hN : NoFail (guardO n nl g σ.pre σ.rank (getAt (norm n nl t).sc σ.rank) L) := fun _ _ => rfl
    obtain ⟨d, h⟩ := runList_cov C (E1 g) true (norm n nl t) (runList_nofail hN _ _ _ rfl)
    exact ⟨d + 1, ((h d (Nat.le_refl _) _ (Leq.rfl' _) (run_nofail _ _ _ _ _ _ _ _ rfl)).1 hc).bad.symm.trans hc⟩

/-- `wrap`'s answers are the reference's own, at some depth. -/
theorem down (hn : 0 < n) (ok : RefOk n nl hid P E1) (d : Nat) :
    Cov RM (oracleN n nl hid E1) (wrap n nl P (oracleN n nl hid E1 d) (ends n nl hid E1)) := by
  intro g s hs _
  have k := self_all hn ok d g (dull (P.dead g).1 s) s hs (dull_idem _ _)
  have mono := fun d' (hd : d ≤ d') => oracleN_mono (R := RM) n nl hid E1 hd g s hs
    (oracleN_nofail _ _ _ _ _ _ _) (oracleN_nofail _ _ _ _ _ _ _)
  have k := k.ofS (R := RM)
  have hj := fun d hb => ends_eq (n := n) (nl := nl) (hid := hid) (E := E1) (d := d) (g := g) hs hb
  simp only [wrap, answer]
  split
  · refine ⟨d, fun d' hd _ => Leq.trans ?_ (mono d' hd)⟩
    exact ⟨fun hb => have k := k.1 hb
      blend_eqv' (oracleN_tidy _ _ _ _ _ _ _) k.2.1 (fun _ _ => by rw [hj d k.1]) (Eq.trans hb k.1.symm) k.2.2, k.2⟩
  · rename_i σ hσ
    cases hp : allHold (norm n nl s) σ.pre with
    | false =>
      refine ⟨d, fun d' hd _ => Leq.trans ?_ (mono d' hd)⟩
      refine ⟨fun hb => ?_, fun hb => ?_⟩
      · have hb : (oracleN n nl hid E1 d g (dull (P.dead g).1 s)).bad = false := hb
        have k := k.1 hb
        refine blend_eqv' (oracleN_tidy _ _ _ _ _ _ _)
          ((view_mix_false (oracleN_lists hn hb)).trans k.2.1) (fun _ _ => by rw [hj d k.1])
          (Eq.trans hb k.1.symm) ?_
        rw [live_mix_false]; exact k.2.2
      · show RM.P (live (mix n nl false (runList noO true σ.code (norm n nl s)) (oracleN n nl hid E1 d g (dull (P.dead g).1 s))).out) _
        rw [live_mix_false]; exact k.2 hb
    | true =>
      obtain ⟨D, hD⟩ := term_all ok hσ _ s rfl hs hp
      refine ⟨D, fun d' hd _ => ⟨fun _ => ?_, fun hb => by cases hb⟩⟩
      have hb' := (oracleN_stable hs hd hD).bad.symm.trans hD
      refine blend_eqv' (oracleN_tidy _ _ _ _ _ _ _) ?_ (fun _ _ => by rw [hj d' hb']) hb'.symm ?_
      · rw [view_mix_true ((runList_good _ hn _ _ _ (norm_good n nl s)).2)]
        exact (sum_all hn ok d' g σ hσ s hs hp hb').symm
      · rw [live_mix_true]; exact Skip.snaps (quiet_all ok hσ d' s)

theorem unf_down {W : Oracle} (hW : NoFail W) (h : Cov RM (oracleN n nl hid E1) W) (u : String) (k : Nat) :
    Cov RM (oracleN n nl hid E1) (unf n nl E1 u k W) := by
  induction k with
  | zero => exact h
  | succ k ih =>
    intro g s hs a
    simp only [unf, hs, Bool.not_false] at a ⊢
    cases hu : u == g with
    | false => rw [hu] at a; exact h g s hs a
    | true =>
      obtain ⟨d, h'⟩ := runList_cov ih (E1 g) true (norm n nl s)
        (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl)
      refine ⟨d + 1, fun d' hd _ => ?_⟩
      obtain ⟨d', rfl⟩ : ∃ e, d' = e + 1 := ⟨d' - 1, by omega⟩
      exact ((h' d' (by omega) _ (Leq.rfl' _) (run_nofail _ _ _ _ _ _ _ _ rfl)).tidy n).unlogM

theorem demand_ok (r : St) (h : r.fail = false) : demand true r = r := by
  obtain ⟨_, _, _, _, _, _⟩ := r
  simp only [demand, Bool.not_true] at h ⊢
  rw [h]

/-- The candidate's functions get as far as the reference's … -/
def Fwd (n nl : Nat) (hid : List Nat) (P : Plan) (E1 E2 : String → Cmds) (d : Nat) : Prop :=
  ∀ h t, t.halted = false → allHold (norm n nl t) (P.con h).pre = true →
    ∃ D, ∀ d', D ≤ d' → LeqU RE n (P.dead (P.con h).fn).2 (oracleN n nl hid E1 d (P.con h).fn t)
      (oracleN n nl hid E2 d' h t)

/-- … and do nothing else. -/
def Bwd (n nl : Nat) (hid : List Nat) (P : Plan) (E1 E2 : String → Cmds) (d : Nat) : Prop :=
  ∀ h t, t.halted = false → allHold (norm n nl t) (P.con h).pre = true →
    ∃ D, ∀ d', D ≤ d' → LeqU RM n (P.dead (P.con h).fn).2 (oracleN n nl hid E2 d h t)
      (oracleN n nl hid E1 d' (P.con h).fn t)

theorem call_fwd (hn : 0 < n) (ok : PlanOk n nl hid P E1 E2) {d : Nat} (F : Fwd n nl hid P E1 E2 d) :
    Cov RE (oracleN n nl hid E2) (wrapC n nl P (oracleN n nl hid E1 d) (ends n nl hid E2)) := by
  intro h s hs hf
  have hp : allHold (norm n nl s) (P.con h).pre = true := by
    simpa only [wrapC, demand, Bool.not_eq_false'] using hf
  obtain ⟨D, H⟩ := F h s hs hp
  refine ⟨D, fun d' hd _ => ?_⟩
  have k := (self_all hn ok.toRefOk d (P.con h).fn (dull (P.dead (P.con h).fn).1 s) s hs (dull_idem _ _)).ofS.trans
    (H d' hd)
  simp only [wrapC, hp]
  rw [demand_ok _ rfl]
  exact ⟨fun hb => have k := k.1 hb
    blend_eqv' (oracleN_tidy _ _ _ _ _ _ _) k.2.1 (fun _ _ => by rw [ends_eq hs k.1]) (Eq.trans hb k.1.symm) k.2.2,
    k.2⟩

theorem call_bwd (hn : 0 < n) (ok : PlanOk n nl hid P E1 E2) {d : Nat} (B : Bwd n nl hid P E1 E2 d) :
    Cov RM (fun d' => wrapC n nl P (oracleN n nl hid E1 d') (ends n nl hid E2)) (oracleN n nl hid E2 d) := by
  intro h s hs _
  cases hp : allHold (norm n nl s) (P.con h).pre with
  | false => exact ⟨0, fun _ _ hf => by simp [wrapC, demand, hp] at hf⟩
  | true =>
    obtain ⟨D, H⟩ := B h s hs hp
    refine ⟨D, fun d' hd _ => ?_⟩
    have k := (H d' hd).trans
      (self_all hn ok.toRefOk d' (P.con h).fn s (dull (P.dead (P.con h).fn).1 s) hs (dull_idem _ _).symm).ofS
    simp only [wrapC, hp]
    rw [demand_ok _ rfl]
    exact ⟨fun hb => have k := k.1 hb
      blend_eqv (oracleN_tidy _ _ _ _ _ _ _) k.2.1 (fun _ _ => by rw [ends_eq hs hb]) (hb.trans k.1.symm) k.2.2,
      k.2⟩

theorem fwd_all (hn : 0 < n) (ok : PlanOk n nl hid P E1 E2) (d : Nat) : Fwd n nl hid P E1 E2 d := by
  induction d with
  | zero =>
    intro h t _ _
    refine ⟨0, fun _ _ => ⟨fun k => by simp [oracleN, lost, St.logged] at k, fun _ => ?_⟩⟩
    show effs _ <+: _
    simp only [oracleN, live_logged, effs_append]
    exact List.nil_prefix
  | succ d F =>
    intro h t _ hp
    obtain ⟨on, u, k, hr⟩ := ok.con h
    have M := hr (oracleN n nl hid E1 d) (ends n nl hid E1) (ends n nl hid E2) (getAt t.sc)
      (fun r => (getL t.ls r).len) (fun r => (getL t.ls r).has) (fun r => (getL t.ls r).val) hp
    have hW := wrap_nofail (n := n) (nl := nl) (P := P.cut on) (oracleN n nl hid E1 d) (ends n nl hid E1)
    have k1 := (unf_up hW (up hn (ok.toRefOk.cut on) (sum_all hn (ok.toRefOk.cut on) d)) u k).run (cs := E1 (P.con h).fn) (pc := true)
      (s := norm n nl t) (run_nofail _ _ _ _ _ _ _ _ rfl) (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl)
    obtain ⟨D, k2⟩ := runList_cov (call_fwd hn ok F) (E2 h) true (norm n nl t) M.1
    refine ⟨D + 1, fun d' hd => ?_⟩
    obtain ⟨d', rfl⟩ : ∃ e, d' = e + 1 := ⟨d' - 1, by omega⟩
    have k3 := (k1.toU.trans M.leqU).trans
      (k2 d' (by omega) _ (Leq.rfl' _) (run_nofail _ _ _ _ _ _ _ _ rfl)).toU
    exact k3.tidyL.tidyR.logged

theorem bwd_all (hn : 0 < n) (ok : PlanOk n nl hid P E1 E2) (d : Nat) : Bwd n nl hid P E1 E2 d := by
  induction d with
  | zero =>
    intro h t _ _
    refine ⟨0, fun d' _ => ⟨fun k => by simp [oracleN, lost, St.logged] at k, fun _ => ?_⟩⟩
    cases d' <;> simp only [oracleN, live_logged] <;>
      exact ⟨[snapOf hid t], _, rfl, Skip.rfl' _⟩
  | succ d B =>
    intro h t _ hp
    obtain ⟨on, u, k, hr⟩ := ok.con h
    obtain ⟨D0, k1⟩ := runList_cov (call_bwd hn ok B) (E2 h) true (norm n nl t) (run_nofail _ _ _ _ _ _ _ _ rfl)
    have M := hr (oracleN n nl hid E1 D0) (ends n nl hid E1) (ends n nl hid E2) (getAt t.sc)
      (fun r => (getL t.ls r).len) (fun r => (getL t.ls r).has) (fun r => (getL t.ls r).val) hp
    have hW := wrap_nofail (n := n) (nl := nl) (P := P.cut on) (oracleN n nl hid E1 D0) (ends n nl hid E1)
    obtain ⟨D, k2⟩ := runList_cov (unf_down hW (down hn (ok.toRefOk.cut on) D0) u k) (E1 (P.con h).fn) true (norm n nl t)
      (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl)
    refine ⟨D + 1, fun d' hd => ?_⟩
    obtain ⟨d', rfl⟩ : ∃ e, d' = e + 1 := ⟨d' - 1, by omega⟩
    have k3 := ((k1 D0 (Nat.le_refl _) _ (Leq.rfl' _) M.1).toU.trans M.leqU').trans
      (k2 d' (by omega) _ (Leq.rfl' _) (run_nofail _ _ _ _ _ _ _ _ rfl)).toU
    exact k3.tidyL.tidyR.logged

/-- For programs that call the two sides' functions: whatever the reference
    does within depth `d`, the candidate does too. -/
theorem plan_fwd (hn : 0 < n) (ok : PlanOk n nl hid P E1 E2) (ref cand : Cmds) (I : Init) (on : Bool) (u : String)
    (k : Nat) (d : Nat) :
    ∃ (O : Oracle) (J1 J2 : Junk),
      Leq RE (run (oracleN n nl hid E1 d) n nl ref I) (run (unf n nl E1 u k (wrap n nl (P.cut on) O J1)) n nl ref I) ∧
      ((run (wrapC n nl P O J2) n nl cand I).fail = false →
        ∃ D, ∀ d', D ≤ d' →
          Leq RE (run (wrapC n nl P O J2) n nl cand I) (run (oracleN n nl hid E2 d') n nl cand I)) := by
  have hW := wrap_nofail (n := n) (nl := nl) (P := P.cut on) (oracleN n nl hid E1 d) (ends n nl hid E1)
  refine ⟨_, _, ends n nl hid E2, (unf_up hW (up hn (ok.toRefOk.cut on) (sum_all hn (ok.toRefOk.cut on) d)) u k).run
    (run_nofail _ _ _ _ _ _ _ _ rfl) (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl), fun h => ?_⟩
  obtain ⟨D, k2⟩ := runList_cov (call_fwd hn ok (fwd_all hn ok d)) cand true _ h
  exact ⟨D, fun d' hd => k2 d' hd _ (Leq.rfl' _) (run_nofail _ _ _ _ _ _ _ _ rfl)⟩

/-- Whatever the candidate does within depth `d`, the reference does too. -/
theorem plan_bwd (hn : 0 < n) (ok : PlanOk n nl hid P E1 E2) (ref cand : Cmds) (I : Init) (on : Bool) (u : String)
    (k : Nat) (d : Nat) :
    ∃ (O : Oracle) (J1 J2 : Junk),
      ((run (wrapC n nl P O J2) n nl cand I).fail = false →
        Leq RM (run (oracleN n nl hid E2 d) n nl cand I) (run (wrapC n nl P O J2) n nl cand I)) ∧
      ∃ D, ∀ d', D ≤ d' →
        Leq RM (run (unf n nl E1 u k (wrap n nl (P.cut on) O J1)) n nl ref I) (run (oracleN n nl hid E1 d') n nl ref I) := by
  obtain ⟨D0, k1⟩ := runList_cov (call_bwd hn ok (bwd_all hn ok d)) cand true
    ⟨initSlots I.sc 0 n, initLs I 0 nl, false, [], false, false⟩ (run_nofail _ _ _ _ _ _ _ _ rfl)
  have hW := wrap_nofail (n := n) (nl := nl) (P := P.cut on) (oracleN n nl hid E1 D0) (ends n nl hid E1)
  refine ⟨oracleN n nl hid E1 D0, ends n nl hid E1, ends n nl hid E2,
    fun h => k1 D0 (Nat.le_refl _) _ (Leq.rfl' _) h, ?_⟩
  obtain ⟨D, k2⟩ := runList_cov (unf_down hW (down hn (ok.toRefOk.cut on) D0) u k) ref true
    ⟨initSlots I.sc 0 n, initLs I 0 nl, false, [], false, false⟩
    (runList_nofail (unf_nofail hW _ _ _) _ _ _ rfl)
  exact ⟨D, fun d' hd => k2 d' hd _ (Leq.rfl' _) (run_nofail _ _ _ _ _ _ _ _ rfl)⟩

end
end Mcf
