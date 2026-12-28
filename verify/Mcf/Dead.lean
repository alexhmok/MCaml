import Mcf.Sem

/-
  Recursive functions whose bodies need not end in the SAME state.

  `D g = (I, U)` names slots of the function `g`: `I`, whose values on entry
  do not matter, and `U`, whose values on exit do not. The sets are chosen by
  the proof generator and are NOT trusted: `BodyRel` makes every body prove
  its own sets (the reference and the candidate start from states that
  differ on `I`, and must agree outside `U`) while assuming no more of the
  functions it calls than what they prove (`wrap`: a call's result depends
  on nothing in the callee's `I`, and is arbitrary, separately on each side,
  on the callee's `U`). A wrong set only makes a proof fail.
-/
namespace Mcf

@[simp] def memN : List Nat → Nat → Bool
  | [], _ => false
  | d :: ds, k => (k == d) || memN ds k

abbrev Dead := String → List Nat × List Nat

/-- `0` in the slots of `I`, and everywhere if the call is gated off (`h`). -/
@[simp] def maskSc (h : Bool) (I : List Nat) (i : Nat) : List Val → List Val
  | [] => []
  | v :: vs => (bif h || memN I i then 0 else v) :: maskSc h I (i + 1) vs

/-- What a call may depend on. -/
def dull (I : List Nat) (s : St) : St := ⟨maskSc s.halted I 0 s.sc, s.ls, s.halted, []⟩

/-- What a caller may depend on. -/
def hide (n : Nat) (U : List Nat) (r : St) : St :=
  ⟨initSlots (fun k => bif memN U k then 0 else getAt r.sc k) 0 n, r.ls, false, r.out⟩

/-- `r`, with the slots of `U` given by `j`. -/
def blend (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) : St :=
  ⟨initSlots (fun k => bif memN U k then j k else getAt r.sc k) 0 n, r.ls, false, r.out⟩

/-- Contents of the slots a call leaves arbitrary. -/
abbrev Junk := String → St → Nat → Val

def wrap (n : Nat) (D : Dead) (O : Oracle) (J : Junk) : Oracle :=
  fun g s => blend n (D g).2 (O g (dull (D g).1 s)) (J g s)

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

/-- `O1` and `O2` agree as far as `D` says. -/
def Agree (n : Nat) (D : Dead) (O1 O2 : Oracle) : Prop :=
  ∀ g s t, dull (D g).1 s = dull (D g).1 t → hide n (D g).2 (O1 g s) = hide n (D g).2 (O2 g t)

/-- Results have the form `oracleN` gives them. -/
def Tidy (n : Nat) (O : Oracle) : Prop := ∀ g s, tidy n (O g s) = O g s

theorem blend_hide {n : Nat} {U : List Nat} {r : St} (h : tidy n r = r) :
    blend n U (hide n U r) (getAt r.sc) = r := by
  conv => rhs; rw [← h]
  simp only [blend, hide, tidy]
  congr 1
  refine initSlots_congr 0 n fun k hk => ?_
  rw [getAt_initSlots _ 0 n k (by omega)]
  simp only [Nat.zero_add]
  cases memN U k <;> rfl

/-- Two oracles that agree are the SAME oracle `O` up to junk. -/
theorem agree_wrap {n : Nat} {D : Dead} {O1 O2 : Oracle} (h : Agree n D O1 O2)
    (h1 : Tidy n O1) (h2 : Tidy n O2) :
    ∃ (O : Oracle) (J1 J2 : Junk), O1 = wrap n D O J1 ∧ O2 = wrap n D O J2 := by
  refine ⟨fun g m => hide n (D g).2 (O1 g m), fun g s => getAt (O1 g s).sc,
    fun g s => getAt (O2 g s).sc, ?_, ?_⟩ <;> funext g s <;> simp only [wrap]
  · rw [h g (dull (D g).1 s) s (dull_idem _ _), ← h g s s rfl, blend_hide (h1 g s)]
  · rw [h g (dull (D g).1 s) s (dull_idem _ _), blend_hide (h2 g s)]

/-- The per-body statement: from states that agree outside `I`, with callees
    that keep to `D`, the two bodies end in states that agree outside `U`. -/
def BodyRel (n nl : Nat) (D : Dead) (I U : List Nat) (a b : Cmds) : Prop :=
  ∀ (O : Oracle) (J1 J2 : Junk) (sc sc' len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val),
    hide n U (runList (wrap n D O J1) true a (mkSt n nl (entry sc) len0 ih iv)) =
    hide n U (runList (wrap n D O J2) true b
      (mkSt n nl (entry fun k => bif memN I k then sc' k else sc k) len0 ih iv))

theorem tidy_tidy (n : Nat) (r : St) : tidy n (tidy n r) = tidy n r := by
  simp only [tidy]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

theorem tidy_lost (n : Nat) (o) : tidy n (lost n o) = lost n o := by
  simp only [tidy, lost]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega)]

theorem oracleN_tidy (n nl : Nat) (E : String → Cmds) (d : Nat) : Tidy n (oracleN n nl E d) := by
  intro g s
  cases d <;> simp only [oracleN] <;> cases s.halted <;>
    simp only [Bool.cond_true, Bool.cond_false, tidy_lost, tidy_tidy]

theorem hide_tidy (n : Nat) (U : List Nat) (r : St) : hide n U (tidy n r) = hide n U r := by
  simp only [hide, tidy]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]

/-- Regression verification with dead slots: bodies that satisfy `BodyRel`
    give depth-bounded semantics that agree as far as `D` says, at every
    depth. -/
theorem oracleN_agree (n nl : Nat) (D : Dead) (E1 E2 : String → Cmds)
    (h : ∀ g, BodyRel n nl D (D g).1 (D g).2 (E1 g) (E2 g)) (d : Nat) :
    Agree n D (oracleN n nl E1 d) (oracleN n nl E2 d) := by
  induction d with
  | zero =>
    intro g s t hst
    have hh : s.halted = t.halted := by simpa only [dull] using congrArg St.halted hst
    simp only [oracleN, hh]
  | succ d ih =>
    intro g s t hst
    have hh : s.halted = t.halted := by simpa only [dull] using congrArg St.halted hst
    have hl : s.ls = t.ls := by simpa only [dull] using congrArg St.ls hst
    simp only [oracleN, hh]
    cases ht : t.halted with
    | true => rfl
    | false =>
      simp only [Bool.cond_false, hide_tidy]
      obtain ⟨O, J1, J2, e1, e2⟩ := agree_wrap ih (oracleN_tidy _ _ _ _) (oracleN_tidy _ _ _ _)
      rw [e1, e2]
      have hs := h g O J1 J2 (getAt s.sc) (getAt t.sc) (fun r => (getL s.ls r).len)
        (fun r => (getL s.ls r).has) (fun r => (getL s.ls r).val)
      have hsc : maskSc false (D g).1 0 s.sc = maskSc false (D g).1 0 t.sc := by
        have := congrArg St.sc hst
        simpa only [dull, hh, ht] using this
      have hf : (fun k => bif memN (D g).1 k then getAt t.sc k else getAt s.sc k) = getAt t.sc := by
        funext k
        cases hk : memN (D g).1 k with
        | true => rfl
        | false => exact getAt_of_mask _ _ _ 0 k hsc (by rw [Nat.zero_add]; exact hk)
      rw [hf] at hs
      simpa only [norm, hl] using hs

/-! ### A body that is the same on both sides -/

mutual
/-- Every function `c` calls as an oracle satisfies `p`. -/
def callsAll (p : String → Bool) : Cmd → Bool
  | .exec _ c | .retRun c | .retCall c => callsAll p c
  | .call _ _ _ b => callsAllL p b
  | .rcall g _ _ => p g
  | _ => true
def callsAllL (p : String → Bool) : Cmds → Bool
  | .nil => true
  | .cons c cs => callsAll p c && callsAllL p cs
end

mutual
theorem step_congr {O1 O2 : Oracle} {p : String → Bool} (h : ∀ g, p g = true → O1 g = O2 g) :
    ∀ (c : Cmd) (pc : Bool) (s : St), callsAll p c = true → step O1 pc c s = step O2 pc c s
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
    ∀ (cs : Cmds) (pc : Bool) (s : St), callsAllL p cs = true →
      runList O1 pc cs s = runList O2 pc cs s
  | .nil, _, _, _ => by simp only [runList]
  | .cons c cs, pc, s, hc => by
      simp only [callsAllL, Bool.and_eq_true] at hc
      simp only [runList, step_congr h c _ s hc.1, runList_congr h cs pc _ hc.2]
end

/-- `g` has no dead slots. -/
def strict (D : Dead) (g : String) : Bool := (D g).1.isEmpty && (D g).2.isEmpty

/-- The same body on both sides, calling only functions without dead slots. -/
theorem bodyRel_self {n nl : Nat} {D : Dead} {a : Cmds} (h : callsAllL (strict D) a = true) :
    BodyRel n nl D [] [] a a := by
  intro O J1 J2 sc sc' len0 ih iv
  have : ∀ g, strict D g = true → wrap n D O J1 g = wrap n D O J2 g := by
    intro g hg
    simp only [strict, Bool.and_eq_true, List.isEmpty_iff] at hg
    funext s
    simp only [wrap, hg.1, hg.2, blend, memN, Bool.cond_false]
  rw [runList_congr this a true _ h]
  rfl

end Mcf
