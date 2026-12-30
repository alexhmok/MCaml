import Mcf.Sem

/-
  Replacing the oracle of a run by better and better ones.

  `a ⊑ b` (`Leq`): `b` is a run that got at least as far as `a`. If `a` was
  not cut off (`bad`), `b` ended in the same state; if it was, `b`'s log
  starts with `a`'s. `runList_cov`: if every answer of `L` is below the
  answers of `Os d` for all large `d`, so is a whole run (it makes finitely
  many calls).

  Logs are compared by what happened (`live`), up to a relation `R`: the
  proof needs little of it (`LogRel`). Mcf/Dead.lean uses it twice.
-/
namespace Mcf

abbrev Log := List (Bool × Ev)

/-- The entries that happened. -/
def live (o : Log) : Log := o.filter (·.1)

theorem live_append (a b) : live (a ++ b) = live a ++ live b := by simp [live]

theorem live_map (pc : Bool) (o : Log) :
    live (o.map fun e => (pc && e.1, e.2)) = bif pc then live o else [] := by
  induction o with
  | nil => cases pc <;> rfl
  | cons e es ih =>
    obtain ⟨g, t⟩ := e
    simp only [live] at ih
    cases pc <;> cases g <;> simp_all [live]

/-- `F a b`: the logs of two finished runs agree. `P a b`: the log `a` of a
    run that was cut off agrees with the beginning of `b`. -/
structure LogRel where
  F : Log → Log → Prop
  P : Log → Log → Prop
  refl : ∀ a, F a a
  trans : ∀ {a b c}, F a b → F b c → F a c
  app : ∀ {a b c d}, F a b → F c d → F (a ++ c) (b ++ d)
  fp : ∀ {a b}, F a b → P a b
  appP : ∀ {a b c d}, F a b → P c d → P (a ++ c) (b ++ d)
  ext : ∀ {a b} (x), P a b → P a (b ++ x)
  transP : ∀ {a b c}, P a b → P b c → P a c

/-- `s` with another log. -/
def St.withOut (s : St) (o : Log) : St := { s with out := o }

/-- Equal states, logs up to `R`. -/
def Eqv (R : LogRel) (a b : St) : Prop := ∃ o, a = b.withOut o ∧ R.F (live o) (live b.out)

def Leq (R : LogRel) (a b : St) : Prop :=
  (a.bad = false → Eqv R a b) ∧ (a.bad = true → R.P (live a.out) (live b.out))

variable {R : LogRel}

theorem Eqv.rfl' (a : St) : Eqv R a a := ⟨a.out, rfl, R.refl _⟩
theorem Eqv.trans {a b c : St} (h : Eqv R a b) (h' : Eqv R b c) : Eqv R a c := by
  obtain ⟨o, rfl, e⟩ := h
  obtain ⟨o', rfl, e'⟩ := h'
  exact ⟨o, rfl, R.trans e e'⟩
theorem Eqv.bad {a b : St} (h : Eqv R a b) : a.bad = b.bad := by obtain ⟨o, rfl, _⟩ := h; rfl
theorem Eqv.log {a b : St} (h : Eqv R a b) : R.F (live a.out) (live b.out) := by
  obtain ⟨o, rfl, e⟩ := h; exact e
theorem Eqv.halted {a b : St} (h : Eqv R a b) : a.halted = b.halted := by
  obtain ⟨o, rfl, _⟩ := h; rfl
theorem Leq.rfl' (a : St) : Leq R a a := ⟨fun _ => Eqv.rfl' a, fun _ => R.fp (R.refl _)⟩
theorem Leq.log {a b : St} (h : Leq R a b) : R.P (live a.out) (live b.out) := by
  cases hb : a.bad with
  | false => exact R.fp (h.1 hb).log
  | true => exact h.2 hb
theorem Leq.trans {a b c : St} (h : Leq R a b) (h' : Leq R b c) : Leq R a c :=
  ⟨fun hb => (h.1 hb).trans (h'.1 ((h.1 hb).bad.symm.trans hb)), fun _ => R.transP h.log h'.log⟩

theorem normIdx_out (s : St) (o l i) : normIdx (s.withOut o) l i = normIdx s l i := by
  cases i <;> rfl
theorem evalCond_out (s : St) (o c) : evalCond (s.withOut o) c = evalCond s c := by
  cases c with
  | «matches» => rfl
  | cmp => rfl
  | «exists» => rfl
  | data p =>
    simp only [evalCond, pathExists, locIdx, locOk, normIdx_out]
    cases p.field <;> rfl
theorem holds_out (s : St) (o c) : holds (s.withOut o) c = holds s c := by
  simp only [holds, evalCond_out]
theorem allHold_out (s : St) (o) : ∀ l, allHold (s.withOut o) l = allHold s l
  | [] => rfl
  | _ :: l => by simp only [allHold, holds_out, allHold_out s o l]
theorem initHold_out (s : St) (o) : ∀ l, initHold (s.withOut o) l = initHold s l
  | [] => rfl
  | [_] => rfl
  | _ :: y :: l => by
      simp only [initHold, holds_out]
      exact congrArg _ (initHold_out s o (y :: l))
theorem lastHold_out (s : St) (o) : ∀ l, lastHold (s.withOut o) l = lastHold s l
  | [] => rfl
  | [_] => by simp only [lastHold, holds_out]
  | _ :: y :: l => by
      simp only [lastHold]
      exact lastHold_out s o (y :: l)
theorem sread_out (s : St) (o p) : sread (s.withOut o) p = sread s p := by
  simp only [sread, locIdx, locOk, normIdx_out]
  cases p.field <;> rfl
theorem swrite_out (g : Bool) (s : St) (o p v) :
    swrite g (s.withOut o) p v = (swrite g s p v).withOut o := by
  simp only [swrite, locIdx, locOk, normIdx_out]
  cases p.field <;> rfl
theorem applyStores_out (f r ok) (o) : ∀ (l : List Sub) (s : St),
    applyStores f r ok l (s.withOut o) = (applyStores f r ok l s).withOut o
  | [], _ => rfl
  | .storeResult k :: l, s => applyStores_out f r ok o l (s.setIf f k r)
  | .storeSuccess k :: l, s => applyStores_out f r ok o l (s.setIf f k (bif ok then 1 else 0))
  | .storeElem _ _ :: l, s => by
      simp only [applyStores, swrite_out]
      exact applyStores_out f r ok o l _
  | .cond _ _ :: l, s => applyStores_out f r ok o l s
theorem bindArgs_out (pc : Bool) (s : St) (o) : ∀ (l : List (Nat × Nat)) (t : St),
    bindArgs pc (s.withOut o) l (t.withOut o) = (bindArgs pc s l t).withOut o
  | [], _ => rfl
  | (h, a) :: l, t => bindArgs_out pc s o l (t.setIf pc h (s.get a))

theorem swrite_keep (g : Bool) (s : St) (p v) :
    (swrite g s p v).out = s.out ∧ (swrite g s p v).bad = s.bad ∧ (swrite g s p v).fail = s.fail := by
  simp only [swrite]; cases p.field <;> exact ⟨rfl, rfl, rfl⟩
theorem applyStores_keep (f r ok) : ∀ (l : List Sub) (s : St),
    (applyStores f r ok l s).out = s.out ∧ (applyStores f r ok l s).bad = s.bad ∧
      (applyStores f r ok l s).fail = s.fail
  | [], _ => ⟨rfl, rfl, rfl⟩
  | .storeResult k :: l, s => applyStores_keep f r ok l (s.setIf f k r)
  | .storeSuccess k :: l, s => applyStores_keep f r ok l (s.setIf f k (bif ok then 1 else 0))
  | .storeElem res p :: l, s => by
      simp only [applyStores]
      have h := applyStores_keep f r ok l (swrite f s p (bif res then r else bif ok then 1 else 0))
      have k := swrite_keep f s p (bif res then r else bif ok then 1 else 0)
      exact ⟨h.1.trans k.1, h.2.1.trans k.2.1, h.2.2.trans k.2.2⟩
  | .cond _ _ :: l, s => applyStores_keep f r ok l s
theorem bindArgs_keep (pc : Bool) (s : St) : ∀ (l : List (Nat × Nat)) (t : St),
    (bindArgs pc s l t).out = t.out ∧ (bindArgs pc s l t).bad = t.bad ∧
      (bindArgs pc s l t).fail = t.fail
  | [], _ => ⟨rfl, rfl, rfl⟩
  | (h, a) :: l, t => bindArgs_keep pc s l (t.setIf pc h (s.get a))
theorem opStep_keep (pc d o k) (s : St) :
    (opStep pc d o k s).st.out = s.out ∧ (opStep pc d o k s).st.bad = s.bad ∧
      (opStep pc d o k s).st.fail = s.fail := by
  cases o <;> exact ⟨rfl, rfl, rfl⟩

/-! ### After a cut nothing happens; logs only grow -/

mutual
theorem step_bad (O : Oracle) : ∀ (c : Cmd) (pc : Bool) (s : St), s.bad = true →
    (step O pc c s).st.bad = true ∧ live (step O pc c s).st.out = live s.out
  | .set _ _, _, _, h | .add _ _, _, _, h | .remove _ _, _, _, h | .get _, _, _, h
  | .ret _, _, _, h | .sget _, _, _, h | .sset _ _, _, _, h | .sappend _ _, _, _, h
  | .sremove _ _, _, _, h => by
      simp only [step]; exact ⟨h, by first | rfl | trivial⟩
  | .effect _ _, pc, _, h => by
      simp only [step]; exact ⟨h, by simp [live_append, h, live]⟩
  | .op d o k, pc, s, h => by
      simp only [step]; have k := opStep_keep pc d o k s; exact ⟨k.2.1.trans h, by rw [k.1]⟩
  | .test subs, _, _, h => by
      simp only [step]; exact ⟨(applyStores_keep _ _ _ _ _).2.1.trans h, by rw [(applyStores_keep _ _ _ _ _).1]⟩
  | .exec subs c, pc, s, h => by
      simp only [step]
      have k := step_bad O c (pc && allHold s (condsOf subs)) s h
      exact ⟨(applyStores_keep _ _ _ _ _).2.1.trans k.1, by rw [(applyStores_keep _ _ _ _ _).1]; exact k.2⟩
  | .retRun c, pc, s, h => by simp only [step]; exact step_bad O c pc s h
  | .retCall c, pc, s, h => by simp only [step]; exact step_bad O c pc s h
  | .call _ tl binds b, pc, s, h => by
      have k := runList_bad O b pc { bindArgs pc s binds s with halted := false }
        ((bindArgs_keep pc s binds s).2.1.trans h)
      have k2 := k.2.trans (congrArg live (bindArgs_keep pc s binds s).1)
      cases tl <;> simp only [step] <;> exact ⟨k.1, k2⟩
  | .rcall _ tl _, pc, s, h => by
      cases tl <;> simp only [step, St.keepRet, St.sel, h, Bool.true_or, Bool.not_true, Bool.and_false,
        Bool.false_and, live_append] <;> refine ⟨trivial, ?_⟩ <;>
        simp [live, List.filter_eq_nil_iff]
theorem runList_bad (O : Oracle) : ∀ (cs : Cmds) (pc : Bool) (s : St), s.bad = true →
    (runList O pc cs s).bad = true ∧ live (runList O pc cs s).out = live s.out
  | .nil, _, _, h => by simp only [runList]; exact ⟨h, trivial⟩
  | .cons c cs, pc, s, h => by
      have k := step_bad O c (pc && !s.halted) s h
      have k' := runList_bad O cs pc _ k.1
      simp only [runList]; exact ⟨k'.1, k'.2.trans k.2⟩
end

theorem runList_ok (O : Oracle) {cs pc s} (h : (runList O pc cs s).bad = false) : s.bad = false := by
  cases hb : s.bad with
  | false => rfl
  | true => rw [(runList_bad O cs pc s hb).1] at h; cases h

mutual
theorem step_ext (O : Oracle) : ∀ (c : Cmd) (pc : Bool) (s : St),
    ∃ x, live (step O pc c s).st.out = live s.out ++ x
  | .set _ _, _, _ | .add _ _, _, _ | .remove _ _, _, _ | .get _, _, _
  | .ret _, _, _ | .sget _, _, _ | .sset _ _, _, _ | .sappend _ _, _, _
  | .sremove _ _, _, _ => ⟨[], by simp only [step, List.append_nil] <;> rfl⟩
  | .effect _ _, _, _ => by simp only [step, live_append]; exact ⟨_, rfl⟩
  | .op d o k, pc, s => by
      simp only [step]; exact ⟨[], by rw [(opStep_keep pc d o k s).1]; simp⟩
  | .test subs, _, _ => by
      simp only [step]; exact ⟨[], by rw [(applyStores_keep _ _ _ _ _).1]; simp⟩
  | .exec _ c, _, s => by
      simp only [step]; rw [(applyStores_keep _ _ _ _ _).1]; exact step_ext O c _ s
  | .retRun c, pc, s => by simp only [step]; exact step_ext O c pc s
  | .retCall c, pc, s => by simp only [step]; exact step_ext O c pc s
  | .call _ tl binds b, pc, s => by
      obtain ⟨x, k⟩ := runList_ext O b pc { bindArgs pc s binds s with halted := false }
      have k2 := k.trans (congrArg (live · ++ x) (bindArgs_keep pc s binds s).1)
      cases tl <;> simp only [step] <;> exact ⟨x, k2⟩
  | .rcall _ tl _, _, _ => by
      cases tl <;> simp only [step, St.keepRet, St.sel, live_append] <;> exact ⟨_, rfl⟩
theorem runList_ext (O : Oracle) : ∀ (cs : Cmds) (pc : Bool) (s : St),
    ∃ x, live (runList O pc cs s).out = live s.out ++ x
  | .nil, _, _ => ⟨[], by simp only [runList, List.append_nil]⟩
  | .cons c cs, pc, s => by
      obtain ⟨x, h⟩ := step_ext O c (pc && !s.halted) s
      obtain ⟨y, h'⟩ := runList_ext O cs pc (step O (pc && !s.halted) c s).st
      exact ⟨x ++ y, by simp only [runList]; rw [h', h, List.append_assoc]⟩
end

mutual
/-- A broken entry condition stays recorded. -/
theorem step_fail (O : Oracle) : ∀ (c : Cmd) (pc : Bool) (s : St),
    (step O pc c s).st.fail = false → s.fail = false
  | .set _ _, _, _, h | .add _ _, _, _, h | .remove _ _, _, _, h | .get _, _, _, h
  | .ret _, _, _, h | .sget _, _, _, h | .sset _ _, _, _, h | .sappend _ _, _, _, h
  | .sremove _ _, _, _, h | .effect _ _, _, _, h => by simp only [step] at h; exact h
  | .op d o k, pc, s, h => by simp only [step] at h; exact (opStep_keep pc d o k s).2.2 ▸ h
  | .test subs, _, _, h => by simp only [step] at h; exact (applyStores_keep _ _ _ _ _).2.2 ▸ h
  | .exec _ c, _, s, h => by
      simp only [step] at h; exact step_fail O c _ s ((applyStores_keep _ _ _ _ _).2.2 ▸ h)
  | .retRun c, pc, s, h => by simp only [step] at h; exact step_fail O c pc s h
  | .retCall c, pc, s, h => by simp only [step] at h; exact step_fail O c pc s h
  | .call _ tl binds b, pc, s, h => by
      have h' := runList_fail O b pc { bindArgs pc s binds s with halted := false }
        (by cases tl <;> simp only [step] at h <;> exact h)
      exact (bindArgs_keep pc s binds s).2.2 ▸ h'
  | .rcall _ tl _, _, _, h => by
      cases tl <;> simp only [step, St.keepRet, St.sel, Bool.or_eq_false_iff] at h <;> exact h.1
theorem runList_fail (O : Oracle) : ∀ (cs : Cmds) (pc : Bool) (s : St),
    (runList O pc cs s).fail = false → s.fail = false
  | .nil, _, _, h => by simpa only [runList] using h
  | .cons c cs, pc, s, h => by
      simp only [runList] at h; exact step_fail O c _ s (runList_fail O cs pc _ h)
end

/-! ### The covering lemma -/

/-- Every answer of `L` is below those of `Os d` for all large `d`; except
    where a condition is broken. -/
def Cov (R : LogRel) (Os : Nat → Oracle) (L : Oracle) : Prop :=
  ∀ g s, s.halted = false → (L g s).fail = false →
    ∃ d, ∀ d', d ≤ d' → (Os d' g s).fail = false → Leq R (L g s) (Os d' g s)

def OLeq (R : LogRel) (a b : Outcome) : Prop :=
  (a.st.bad = false → Eqv R a.st b.st ∧ a.res = b.res ∧ a.ok = b.ok ∧ a.fired = b.fired) ∧
  (a.st.bad = true → R.P (live a.st.out) (live b.st.out))

theorem OLeq.leq {a b : Outcome} (h : OLeq R a b) : Leq R a.st b.st := ⟨fun k => (h.1 k).1, h.2⟩

theorem selSc_off (rs : List Val) (i : Nat) (l : List Val) : selSc false rs i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]
theorem selLs_off (rs : List LSt) (i : Nat) (l : List LSt) : selLs false rs i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]

/-- What a caller (not cut so far) sees of a call: for a gated-off one, nothing. -/
theorem sel_leq {pc : Bool} {r r' : St} {s s' : St} (hs : Eqv R s s') (hb : s.bad = false)
    (hf : (St.sel pc r s).fail = false) (hf' : (St.sel pc r' s').fail = false)
    (h : pc = true → r.fail = false → r'.fail = false → Leq R r r') :
    Leq R (St.sel pc r s) (St.sel pc r' s') := by
  obtain ⟨o, rfl, l⟩ := hs
  have hb' : s'.bad = false := hb
  cases pc with
  | false =>
    refine ⟨fun _ => ⟨o ++ r.out.map fun e => (false, e.2), ?_, ?_⟩, fun k => ?_⟩
    · simp only [St.sel, St.withOut, selSc_off, selLs_off, Bool.false_and]
    · simp only [St.sel, live_append, live_map, Bool.false_and]
      have : ∀ x : Log, live (x.map fun e => (false, e.2)) = [] := fun x => by
        have := live_map false x; simpa using this
      rw [this, this]; exact R.app l (R.refl _)
    · simp only [St.sel, St.withOut, hb', Bool.false_and, Bool.or_false] at k; cases k
  | true =>
    have h1 : r.fail = false := by
      simp only [St.sel, St.withOut, hb', Bool.or_eq_false_iff, Bool.true_and, Bool.not_false] at hf
      exact hf.2
    have h2 : r'.fail = false := by
      simp only [St.sel, hb', Bool.or_eq_false_iff, Bool.true_and, Bool.not_false] at hf'
      exact hf'.2
    have k := h rfl h1 h2
    refine ⟨fun hc => ?_, fun hc => ?_⟩
    · have hr : r.bad = false := by
        simpa only [St.sel, St.withOut, hb', Bool.true_and, Bool.false_or] using hc
      obtain ⟨o', rfl, l'⟩ := k.1 hr
      refine ⟨o ++ o'.map fun e => (true && !s'.bad && e.1, e.2), rfl, ?_⟩
      simp only [St.sel, live_append, live_map, hb', Bool.not_false, Bool.and_true, Bool.cond_true]
      exact R.app l l'
    · have hr : r.bad = true := by
        simpa only [St.sel, St.withOut, hb', Bool.true_and, Bool.false_or] using hc
      simp only [St.sel, St.withOut, live_append, live_map, hb', Bool.not_false, Bool.and_true, Bool.cond_true]
      exact R.appP l (k.2 hr)

theorem Eqv.setIf {a b : St} (h : Eqv R a b) (pc k v) : Eqv R (a.setIf pc k v) (b.setIf pc k v) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩
theorem Eqv.orHalted {a b : St} (h : Eqv R a b) (v) : Eqv R (a.orHalted v) (b.orHalted v) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩
theorem Leq.keepRet {a b : St} (h : Leq R a b) (v) : Leq R (a.keepRet v) (b.keepRet v) :=
  ⟨fun k => by obtain ⟨o, rfl, e⟩ := h.1 k; exact ⟨o, rfl, e⟩, h.2⟩
theorem Leq.haltedTo {a b : St} (h : Leq R a b) (v) : Leq R (a.haltedTo v) (b.haltedTo v) :=
  ⟨fun k => by obtain ⟨o, rfl, e⟩ := h.1 k; exact ⟨o, rfl, e⟩, h.2⟩

/-- A run that was cut before this command: only its log matters. -/
theorem step_cut {O O' : Oracle} {c pc s s'} (hb : s.bad = true) (h : Leq R s s') {q} :
    OLeq R (step O pc c s) (step O' q c s') := by
  have k := step_bad O c pc s hb
  obtain ⟨x, e⟩ := step_ext O' c q s'
  refine ⟨fun k' => ?_, fun _ => ?_⟩
  · rw [k.1] at k'; cases k'
  · rw [k.2, e]; exact R.ext x (h.2 hb)

/-- An outcome without calls. -/
theorem oleq_of {a b : Outcome} (hb : a.st.bad = false) (h : Eqv R a.st b.st) (h1 : a.res = b.res)
    (h2 : a.ok = b.ok) (h3 : a.fired = b.fired) : OLeq R a b :=
  ⟨fun _ => ⟨h, h1, h2, h3⟩, fun k => by rw [hb] at k; cases k⟩

mutual
theorem step_cov {Os : Nat → Oracle} {L : Oracle} (H : Cov R Os L) :
    ∀ (c : Cmd) (pc : Bool) (s : St), (step L pc c s).st.fail = false → s.bad = false →
      ∃ d, ∀ d', d ≤ d' → ∀ s', Eqv R s s' → (step (Os d') pc c s').st.fail = false →
        OLeq R (step L pc c s) (step (Os d') pc c s')
  | .set _ _, _, s, _, hb | .add _ _, _, s, _, hb
  | .remove _ _, _, s, _, hb | .get _, _, s, _, hb
  | .ret _, _, s, _, hb | .sset _ _, _, s, _, hb
  | .sappend _ _, _, s, _, hb => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ _ => ?_⟩
      subst e
      simp only [step]; exact oleq_of hb ⟨o, rfl, l⟩ rfl rfl rfl
  | .sget p, _, s, _, hb => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ _ => ?_⟩
      subst e
      simp only [step, sread_out]; exact oleq_of hb ⟨o, rfl, l⟩ rfl rfl rfl
  | .sremove r i, _, s, _, hb => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ _ => ?_⟩
      subst e
      simp only [step, normIdx_out]; exact oleq_of hb ⟨o, rfl, l⟩ rfl rfl rfl
  | .effect t rs, pc, s, _, hb => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ _ => ?_⟩
      subst e
      simp only [step]
      exact oleq_of hb ⟨o ++ [(pc && !s'.bad, .eff t (rs.map s'.get))], rfl,
        by simp only [live_append]; exact R.app l (R.refl _)⟩ rfl rfl rfl
  | .op d op k, pc, s, _, hb => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ _ => ?_⟩
      subst e
      simp only [step]
      cases op <;> exact oleq_of hb ⟨o, rfl, l⟩ rfl rfl rfl
  | .test subs, _, s, _, hb => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ _ => ?_⟩
      subst e
      simp only [step, initHold_out, lastHold_out, applyStores_out]
      exact oleq_of ((applyStores_keep _ _ _ _ _).2.1.trans hb)
        ⟨o, rfl, by rw [(applyStores_keep _ _ _ _ _).1]; exact l⟩ rfl rfl rfl
  | .exec subs c, pc, s, hf, hb => by
      simp only [step] at hf
      rw [(applyStores_keep _ _ _ _ _).2.2] at hf
      obtain ⟨d, h⟩ := step_cov H c (pc && allHold s (condsOf subs)) s hf hb
      refine ⟨d, fun d' hd s' ⟨o, e, l⟩ hf' => ?_⟩
      subst e
      simp only [step, allHold_out] at hf' h ⊢
      rw [(applyStores_keep _ _ _ _ _).2.2] at hf'
      have k := h d' hd _ ⟨o, rfl, l⟩ hf'
      refine ⟨fun hc => ?_, fun hc => ?_⟩
      · rw [(applyStores_keep _ _ _ _ _).2.1] at hc
        obtain ⟨⟨o', e1, l1⟩, e2, e3, e4⟩ := k.1 hc
        simp only [e1, e2, e3, e4, applyStores_out]
        exact ⟨⟨o', rfl, by rw [(applyStores_keep _ _ _ _ _).1]; exact l1⟩, trivial, trivial, trivial⟩
      · rw [(applyStores_keep _ _ _ _ _).2.1] at hc
        rw [(applyStores_keep _ _ _ _ _).1, (applyStores_keep _ _ _ _ _).1]
        exact k.2 hc
  | .retRun c, pc, s, hf, hb => by
      simp only [step] at hf
      obtain ⟨d, h⟩ := step_cov H c pc s hf hb
      refine ⟨d, fun d' hd s' hs hf' => ?_⟩
      simp only [step] at hf' ⊢
      have k := h d' hd s' hs hf'
      refine ⟨fun hc => ?_, k.2⟩
      obtain ⟨e1, e2, e3, e4⟩ := k.1 hc
      simp only [e2, e3, e4]
      exact ⟨(e1.setIf _ _ _).orHalted _, trivial, trivial, trivial⟩
  | .retCall c, pc, s, hf, hb => by
      simp only [step] at hf
      obtain ⟨d, h⟩ := step_cov H c pc s hf hb
      refine ⟨d, fun d' hd s' hs hf' => ?_⟩
      simp only [step] at hf' ⊢
      have k := h d' hd s' hs hf'
      refine ⟨fun hc => ?_, k.2⟩
      obtain ⟨e1, e2, e3, e4⟩ := k.1 hc
      exact ⟨e1.orHalted _, e2, e3, e4⟩
  | .call _ tl binds b, pc, s, hf, hb => by
      have hx : (runList L pc b { bindArgs pc s binds s with halted := false }).fail = false := by
        cases tl <;> simp only [step] at hf <;> exact hf
      obtain ⟨d, h⟩ := runList_cov H b pc _ hx
      refine ⟨d, fun d' hd s' ⟨o, e, l⟩ hf' => ?_⟩
      subst e
      have hx' : (runList (Os d') pc b { bindArgs pc s' binds s' with halted := false }).fail = false := by
        cases tl <;> simp only [step] at hf' <;> exact hf'
      have he : Eqv R { bindArgs pc (s'.withOut o) binds (s'.withOut o) with halted := false }
          { bindArgs pc s' binds s' with halted := false } :=
        ⟨o, by rw [bindArgs_out]; rfl, by
          show R.F (live o) (live (bindArgs pc s' binds s').out)
          rw [(bindArgs_keep _ _ _ _).1]; exact l⟩
      have hbb : (bindArgs pc (s'.withOut o) binds (s'.withOut o)).bad = false :=
        (bindArgs_keep _ _ _ _).2.1.trans hb
      have h' := h d' hd _ ⟨fun _ => he, fun k => by
        have k : (bindArgs pc (s'.withOut o) binds (s'.withOut o)).bad = true := k
        rw [hbb] at k; cases k⟩ hx'
      cases tl <;> simp only [step]
      · have h2 := (h'.haltedTo s'.halted).keepRet (s'.get 0)
        exact ⟨fun k => ⟨h2.1 k, rfl, rfl, rfl⟩, h2.2⟩
      · have h2 := h'.haltedTo s'.halted
        exact ⟨fun k => ⟨h2.1 k, rfl, rfl, rfl⟩, h2.2⟩
  | .rcall g tl binds, pc, s, hf, hb => by
      let A : St := { bindArgs pc s binds s with halted := !pc, out := [], bad := false, fail := false }
      have hx : (St.sel pc (L g A) s).fail = false := by
        cases tl <;> simp only [step] at hf <;> exact hf
      have hc : ∃ d, ∀ d', d ≤ d' → pc = true → (L g A).fail = false → (Os d' g A).fail = false →
          Leq R (L g A) (Os d' g A) := by
        by_cases hp : pc = true
        · by_cases hl : (L g A).fail = false
          · obtain ⟨d, h⟩ := H g A (by show (!pc) = false; rw [hp]; rfl) hl
            exact ⟨d, fun d' hd _ _ => h d' hd⟩
          · exact ⟨0, fun _ _ _ h => absurd h hl⟩
        · exact ⟨0, fun _ _ h => absurd h hp⟩
      obtain ⟨d, h⟩ := hc
      refine ⟨d, fun d' hd s' hs hf' => ?_⟩
      have harg : ({ bindArgs pc s' binds s' with
            halted := !pc, out := [], bad := false, fail := false } : St) = A := by
        obtain ⟨o, rfl, _⟩ := hs
        show _ = ({ bindArgs pc (s'.withOut o) binds (s'.withOut o) with
          halted := !pc, out := [], bad := false, fail := false } : St)
        rw [bindArgs_out]; rfl
      have hx' : (St.sel pc (Os d' g A) s').fail = false := by
        cases tl <;> simp only [step, harg] at hf' <;> exact hf'
      have h1 := sel_leq hs hb hx hx' (h d' hd)
      have h0 : s.get 0 = s'.get 0 := by obtain ⟨o, rfl, _⟩ := hs; rfl
      cases tl <;> simp only [step, harg]
      · have h2 := h1.keepRet (s'.get 0)
        rw [h0]
        exact ⟨fun k => ⟨h2.1 k, rfl, rfl, rfl⟩, h2.2⟩
      · exact ⟨fun k => ⟨h1.1 k, rfl, rfl, rfl⟩, h1.2⟩
/-- A run with `L` is below the runs with `Os d`, `d` large. -/
theorem runList_cov {Os : Nat → Oracle} {L : Oracle} (H : Cov R Os L) :
    ∀ (cs : Cmds) (pc : Bool) (s : St), (runList L pc cs s).fail = false →
      ∃ d, ∀ d', d ≤ d' → ∀ s', Leq R s s' → (runList (Os d') pc cs s').fail = false →
        Leq R (runList L pc cs s) (runList (Os d') pc cs s')
  | .nil, _, _, _ => ⟨0, fun _ _ _ hs _ => by simp only [runList]; exact hs⟩
  | .cons c cs, pc, s, hf => by
      simp only [runList] at hf
      obtain ⟨d2, h2⟩ := runList_cov H cs pc _ hf
      cases hb : s.bad with
      | true =>
        refine ⟨d2, fun d' hd s' hs hf' => ?_⟩
        simp only [runList] at hf' ⊢
        exact h2 d' hd _ (step_cut hb hs).leq hf'
      | false =>
        obtain ⟨d1, h1⟩ := step_cov H c (pc && !s.halted) s (runList_fail L cs pc _ hf) hb
        refine ⟨max d1 d2, fun d' hd s' hs hf' => ?_⟩
        have hs' := hs.1 hb
        simp only [runList, ← hs'.halted] at hf' ⊢
        exact h2 d' (by omega) _
          (h1 d' (by omega) s' hs' (runList_fail _ cs pc _ hf')).leq hf'
end

/-- One oracle below another. -/
def Ref (R : LogRel) (O O' : Oracle) : Prop :=
  ∀ g s, s.halted = false → (O g s).fail = false → (O' g s).fail = false → Leq R (O g s) (O' g s)

theorem Ref.run {O O' : Oracle} (h : Ref R O O') {cs pc s} (hf : (runList O pc cs s).fail = false)
    (hf' : (runList O' pc cs s).fail = false) :
    Leq R (runList O pc cs s) (runList O' pc cs s) := by
  obtain ⟨d, k⟩ := runList_cov (Os := fun _ => O') (L := O) (fun g s a b => ⟨0, fun _ _ => h g s a b⟩)
    cs pc s hf
  exact k d (Nat.le_refl _) s (Leq.rfl' s) hf'

/-- Oracles that never record a broken condition. -/
def NoFail (O : Oracle) : Prop := ∀ g s, (O g s).fail = false

mutual
theorem step_nofail {O : Oracle} (H : NoFail O) : ∀ (c : Cmd) (pc : Bool) (s : St),
    s.fail = false → (step O pc c s).st.fail = false
  | .set _ _, _, _, h | .add _ _, _, _, h | .remove _ _, _, _, h | .get _, _, _, h
  | .ret _, _, _, h | .sget _, _, _, h | .sset _ _, _, _, h | .sappend _ _, _, _, h
  | .sremove _ _, _, _, h | .effect _ _, _, _, h => by simp only [step]; exact h
  | .op d o k, pc, s, h => by simp only [step]; exact (opStep_keep pc d o k s).2.2.trans h
  | .test subs, _, _, h => by simp only [step]; exact (applyStores_keep _ _ _ _ _).2.2.trans h
  | .exec _ c, _, s, h => by
      simp only [step]; exact (applyStores_keep _ _ _ _ _).2.2.trans (step_nofail H c _ s h)
  | .retRun c, pc, s, h => by simp only [step]; exact step_nofail H c pc s h
  | .retCall c, pc, s, h => by simp only [step]; exact step_nofail H c pc s h
  | .call _ tl binds b, pc, s, h => by
      have k := runList_nofail H b pc { bindArgs pc s binds s with halted := false }
        ((bindArgs_keep pc s binds s).2.2.trans h)
      cases tl <;> simp only [step] <;> exact k
  | .rcall _ tl _, _, _, h => by
      cases tl <;> simp only [step, St.keepRet, St.sel, h, H _ _, Bool.and_false, Bool.or_false]
theorem runList_nofail {O : Oracle} (H : NoFail O) : ∀ (cs : Cmds) (pc : Bool) (s : St),
    s.fail = false → (runList O pc cs s).fail = false
  | .nil, _, _, h => by simp only [runList]; exact h
  | .cons c cs, pc, s, h => by
      simp only [runList]; exact runList_nofail H cs pc _ (step_nofail H c _ s h)
end

theorem oracleN_nofail (n nl : Nat) (hid : List Nat) (E : String → Cmds) (d : Nat) :
    NoFail (oracleN n nl hid E d) := fun _ _ => by cases d <;> rfl

theorem Leq.tidy {a b : St} (n : Nat) (h : Leq R a b) : Leq R (tidy n a) (tidy n b) :=
  ⟨fun k => by obtain ⟨o, rfl, e⟩ := h.1 k; exact ⟨o, rfl, e⟩, h.2⟩

theorem live_logged (hid : List Nat) (s r : St) :
    live (r.logged hid s).out = [snapOf hid s] ++ live r.out := by
  simp [St.logged, live, snapOf]

theorem Leq.logged {a b : St} {hid : List Nat} {s : St} (h : Leq R a b) :
    Leq R (a.logged hid s) (b.logged hid s) := by
  refine ⟨fun k => ?_, fun k => ?_⟩
  · obtain ⟨o, rfl, e⟩ := h.1 k
    exact ⟨snapOf hid s :: o, rfl, by
      have := R.app (R.refl [snapOf hid s]) e
      rw [live_logged]; simpa [live, snapOf] using this⟩
  · rw [live_logged, live_logged]; exact R.appP (R.refl _) (h.2 k)

theorem oracleN_succ (n nl : Nat) (hid : List Nat) (E : String → Cmds) (d : Nat) :
    Ref R (oracleN n nl hid E d) (oracleN n nl hid E (d + 1)) := by
  induction d with
  | zero =>
    intro g s _ _ _
    refine ⟨fun k => by simp [oracleN, lost, St.logged] at k, fun _ => ?_⟩
    simp only [oracleN, live_logged]
    have := R.ext (live (tidy n (runList (fun _ s => (lost n).logged hid s) true (E g) (norm n nl s))).out)
      (R.fp (R.refl [snapOf hid s]))
    simpa [lost, live] using this
  | succ d ih =>
    intro g s _ _ _
    exact ((ih.run (runList_nofail (oracleN_nofail _ _ _ _ _) _ _ _ rfl)
      (runList_nofail (oracleN_nofail _ _ _ _ _) _ _ _ rfl)).tidy n).logged

theorem oracleN_mono (n nl : Nat) (hid : List Nat) (E : String → Cmds) {d d' : Nat} (h : d ≤ d') :
    Ref R (oracleN n nl hid E d) (oracleN n nl hid E d') := by
  induction h with
  | refl => exact fun g s _ _ _ => Leq.rfl' _
  | step _ ih =>
    exact fun g s a b c => (ih g s a b (oracleN_nofail _ _ _ _ _ _ _)).trans
      (oracleN_succ _ _ _ _ _ g s a (oracleN_nofail _ _ _ _ _ _ _) c)

end Mcf
