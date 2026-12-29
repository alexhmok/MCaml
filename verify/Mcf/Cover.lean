import Mcf.Sem

/-
  Replacing the oracle of a run by better and better ones.

  `Cov Os L`: whenever `L` answers a call without `bad`, `Os d` gives the
  same answer for all large `d`. Then a whole run with `L` that ends without
  `bad` is the run with `Os d`, for all large `d` (`runList_cov`): it makes
  finitely many calls. Used with a constant `Os` (one oracle refines
  another), and with `oracleN` (a terminating run needs a finite depth).

  States are compared up to effects that did not happen (`live`).
-/
namespace Mcf

/-- The effects that happened. -/
def live (o : List (Bool × String × List Val)) : List (Bool × String × List Val) :=
  o.filter (·.1)

theorem live_append (a b) : live (a ++ b) = live a ++ live b := by simp [live]

theorem live_map (pc : Bool) (o) :
    live (o.map fun e => (pc && e.1, e.2)) = bif pc then live o else [] := by
  induction o with
  | nil => cases pc <;> rfl
  | cons e es ih =>
    obtain ⟨g, t⟩ := e
    simp only [live] at ih
    cases pc <;> cases g <;> simp_all [live]

/-- `s` with another effect log. -/
def St.withOut (s : St) (o : List (Bool × String × List Val)) : St := { s with out := o }

def Sim (a b : St) : Prop := ∃ o, a = b.withOut o ∧ live o = live b.out

theorem Sim.rfl' (a : St) : Sim a a := ⟨a.out, rfl, rfl⟩
theorem Sim.trans {a b c : St} (h : Sim a b) (h' : Sim b c) : Sim a c := by
  obtain ⟨o, rfl, e⟩ := h
  obtain ⟨o', rfl, e'⟩ := h'
  exact ⟨o, rfl, e.trans e'⟩
theorem Sim.symm {a b : St} (h : Sim a b) : Sim b a := by
  obtain ⟨o, rfl, e⟩ := h
  exact ⟨b.out, rfl, e.symm⟩
theorem Sim.bad {a b : St} (h : Sim a b) : a.bad = b.bad := by obtain ⟨o, rfl, _⟩ := h; rfl
theorem Sim.live {a b : St} (h : Sim a b) : Mcf.live a.out = Mcf.live b.out := by
  obtain ⟨o, rfl, e⟩ := h; exact e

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
    (swrite g s p v).out = s.out ∧ (swrite g s p v).bad = s.bad := by
  simp only [swrite]; cases p.field <;> exact ⟨rfl, rfl⟩
theorem applyStores_keep (f r ok) : ∀ (l : List Sub) (s : St),
    (applyStores f r ok l s).out = s.out ∧ (applyStores f r ok l s).bad = s.bad
  | [], _ => ⟨rfl, rfl⟩
  | .storeResult k :: l, s => applyStores_keep f r ok l (s.setIf f k r)
  | .storeSuccess k :: l, s => applyStores_keep f r ok l (s.setIf f k (bif ok then 1 else 0))
  | .storeElem res p :: l, s => by
      simp only [applyStores]
      have h := applyStores_keep f r ok l (swrite f s p (bif res then r else bif ok then 1 else 0))
      exact ⟨h.1.trans (swrite_keep _ _ _ _).1, h.2.trans (swrite_keep _ _ _ _).2⟩
  | .cond _ _ :: l, s => applyStores_keep f r ok l s
theorem bindArgs_keep (pc : Bool) (s : St) : ∀ (l : List (Nat × Nat)) (t : St),
    (bindArgs pc s l t).out = t.out ∧ (bindArgs pc s l t).bad = t.bad
  | [], _ => ⟨rfl, rfl⟩
  | (h, a) :: l, t => bindArgs_keep pc s l (t.setIf pc h (s.get a))
theorem opStep_keep (pc d o k) (s : St) :
    (opStep pc d o k s).st.out = s.out ∧ (opStep pc d o k s).st.bad = s.bad := by
  cases o <;> exact ⟨rfl, rfl⟩

/-! ### `bad` never goes away -/

mutual
theorem step_bad (O : Oracle) : ∀ (c : Cmd) (pc : Bool) (s : St),
    (step O pc c s).st.bad = false → s.bad = false
  | .set _ _, _, _, h | .add _ _, _, _, h | .remove _ _, _, _, h | .get _, _, _, h
  | .ret _, _, _, h | .sget _, _, _, h | .sset _ _, _, _, h | .sappend _ _, _, _, h
  | .sremove _ _, _, _, h | .effect _ _, _, _, h => by simp only [step] at h; exact h
  | .op d o k, pc, s, h => by simp only [step] at h; exact (opStep_keep pc d o k s).2 ▸ h
  | .test subs, _, _, h => by simp only [step] at h; exact (applyStores_keep _ _ _ _ _).2 ▸ h
  | .exec _ c, _, s, h => by
      simp only [step] at h; exact step_bad O c _ s ((applyStores_keep _ _ _ _ _).2 ▸ h)
  | .retRun c, pc, s, h => by simp only [step] at h; exact step_bad O c pc s h
  | .retCall c, pc, s, h => by simp only [step] at h; exact step_bad O c pc s h
  | .call _ false binds b, pc, s, h => by
      simp only [step] at h
      have h' := runList_bad O b pc { bindArgs pc s binds s with halted := false } h
      exact (bindArgs_keep pc s binds s).2 ▸ h'
  | .call _ true binds b, pc, s, h => by
      simp only [step] at h
      have h' := runList_bad O b pc { bindArgs pc s binds s with halted := false } h
      exact (bindArgs_keep pc s binds s).2 ▸ h'
  | .rcall _ false _, _, _, h => by
      simp only [step, St.keepRet, St.sel, Bool.or_eq_false_iff] at h; exact h.1
  | .rcall _ true _, _, _, h => by
      simp only [step, St.sel, Bool.or_eq_false_iff] at h; exact h.1
theorem runList_bad (O : Oracle) : ∀ (cs : Cmds) (pc : Bool) (s : St),
    (runList O pc cs s).bad = false → s.bad = false
  | .nil, _, _, h => by simpa only [runList] using h
  | .cons c cs, pc, s, h => by
      simp only [runList] at h; exact step_bad O c _ s (runList_bad O cs pc _ h)
end

/-! ### The covering lemma -/

def Cov (Os : Nat → Oracle) (L : Oracle) : Prop :=
  ∀ g s, s.halted = false → (L g s).bad = false → ∃ d, ∀ d', d ≤ d' → Sim (Os d' g s) (L g s)

def OSim (a b : Outcome) : Prop := Sim a.st b.st ∧ a.res = b.res ∧ a.ok = b.ok ∧ a.fired = b.fired

theorem selSc_off (rs : List Val) (i : Nat) (l : List Val) : selSc false rs i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]
theorem selLs_off (rs : List LSt) (i : Nat) (l : List LSt) : selLs false rs i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]

/-- What a caller sees of a call: for a gated-off one, nothing. -/
theorem sel_sim {pc : Bool} {r r' : St} (s : St) (o) (hl : live o = live s.out)
    (h : pc = true → Sim r r') : Sim (St.sel pc r (s.withOut o)) (St.sel pc r' s) := by
  refine ⟨o ++ r.out.map fun e => (pc && e.1, e.2), ?_, ?_⟩
  · cases pc with
    | false => simp only [St.sel, St.withOut, selSc_off, selLs_off, Bool.false_and]
    | true => obtain ⟨_, rfl, _⟩ := h rfl; rfl
  · simp only [St.sel, live_append, live_map, hl]
    cases pc with
    | false => rfl
    | true => simp only [(h rfl).live]

theorem Sim.keepRet {a b : St} (h : Sim a b) (v) : Sim (a.keepRet v) (b.keepRet v) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩
theorem Sim.haltedTo {a b : St} (h : Sim a b) (v) : Sim (a.haltedTo v) (b.haltedTo v) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩
theorem Sim.orHalted {a b : St} (h : Sim a b) (v) : Sim (a.orHalted v) (b.orHalted v) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩
theorem Sim.setIf {a b : St} (h : Sim a b) (pc k v) : Sim (a.setIf pc k v) (b.setIf pc k v) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩
theorem Sim.halted {a b : St} (h : Sim a b) : a.halted = b.halted := by
  obtain ⟨o, rfl, _⟩ := h; rfl

mutual
theorem step_cov {Os : Nat → Oracle} {L : Oracle} (H : Cov Os L) :
    ∀ (c : Cmd) (pc : Bool) (s : St), (step L pc c s).st.bad = false →
      ∃ d, ∀ d', d ≤ d' → ∀ s', Sim s' s → OSim (step (Os d') pc c s') (step L pc c s)
  | .set _ _, _, s, _ | .add _ _, _, s, _
  | .remove _ _, _, s, _ | .get _, _, s, _
  | .ret _, _, s, _ | .sset _ _, _, s, _
  | .sappend _ _, _, s, _ => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ => ?_⟩
      subst e
      simp only [step]; exact ⟨⟨o, rfl, l⟩, rfl, rfl, rfl⟩
  | .sget p, _, s, _ => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ => ?_⟩
      subst e
      simp only [step, sread_out]; exact ⟨⟨o, rfl, l⟩, rfl, rfl, rfl⟩
  | .sremove r i, _, s, _ => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ => ?_⟩
      subst e
      simp only [step, normIdx_out]; exact ⟨⟨o, rfl, l⟩, rfl, rfl, rfl⟩
  | .effect t rs, pc, s, _ => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ => ?_⟩
      subst e
      simp only [step]
      exact ⟨⟨o ++ [(pc, t, rs.map s.get)], rfl, by simp only [live_append, l]⟩, rfl, rfl, rfl⟩
  | .op d op k, pc, s, _ => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ => ?_⟩
      subst e
      simp only [step]
      cases op <;> exact ⟨⟨o, rfl, l⟩, rfl, rfl, rfl⟩
  | .test subs, _, s, _ => by
      refine ⟨0, fun _ _ s' ⟨o, e, l⟩ => ?_⟩
      subst e
      simp only [step, initHold_out, lastHold_out, applyStores_out]
      exact ⟨⟨o, rfl, by rw [(applyStores_keep _ _ _ _ _).1]; exact l⟩, rfl, rfl, rfl⟩
  | .exec subs c, pc, s, hb => by
      simp only [step] at hb
      rw [(applyStores_keep _ _ _ _ _).2] at hb
      obtain ⟨d, h⟩ := step_cov H c (pc && allHold s (condsOf subs)) s hb
      refine ⟨d, fun d' hd s' ⟨o, e, l⟩ => ?_⟩
      subst e
      obtain ⟨⟨o', e1, l1⟩, e2, e3, e4⟩ := h d' hd _ ⟨o, rfl, l⟩
      simp only [step, allHold_out, e1, e2, e3, e4, applyStores_out]
      exact ⟨⟨o', rfl, by rw [(applyStores_keep _ _ _ _ _).1]; exact l1⟩, rfl, rfl, rfl⟩
  | .retRun c, pc, s, hb => by
      simp only [step] at hb
      obtain ⟨d, h⟩ := step_cov H c pc s hb
      refine ⟨d, fun d' hd s' hs => ?_⟩
      obtain ⟨e1, e2, e3, e4⟩ := h d' hd s' hs
      simp only [step, e2, e3, e4]
      exact ⟨(e1.setIf _ _ _).orHalted _, rfl, rfl, rfl⟩
  | .retCall c, pc, s, hb => by
      simp only [step] at hb
      obtain ⟨d, h⟩ := step_cov H c pc s hb
      refine ⟨d, fun d' hd s' hs => ?_⟩
      obtain ⟨e1, e2, e3, e4⟩ := h d' hd s' hs
      simp only [step, e2, e3, e4]
      exact ⟨e1.orHalted _, rfl, rfl, rfl⟩
  | .call _ tl binds b, pc, s, hb => by
      have hb' : (runList L pc b { bindArgs pc s binds s with halted := false }).bad = false := by
        cases tl <;> simp only [step] at hb <;> exact hb
      obtain ⟨d, h⟩ := runList_cov H b pc _ hb'
      refine ⟨d, fun d' hd s' ⟨o, e, l⟩ => ?_⟩
      subst e
      have h' := h d' hd { bindArgs pc (s.withOut o) binds (s.withOut o) with halted := false }
        ⟨o, by rw [bindArgs_out]; rfl, by
          show live o = live (bindArgs pc s binds s).out
          rw [(bindArgs_keep _ _ _ _).1]; exact l⟩
      cases tl <;> simp only [step]
      · exact ⟨(h'.haltedTo _).keepRet _, rfl, rfl, rfl⟩
      · exact ⟨h'.haltedTo _, rfl, rfl, rfl⟩
  | .rcall g tl binds, pc, s, hb => by
      have hx : ∃ d, ∀ d', d ≤ d' → pc = true →
          Sim (Os d' g { bindArgs pc s binds s with halted := !pc, out := [], bad := false })
            (L g { bindArgs pc s binds s with halted := !pc, out := [], bad := false }) := by
        cases pc with
        | false => exact ⟨0, fun _ _ h => by cases h⟩
        | true =>
          obtain ⟨d, h⟩ := H g { bindArgs true s binds s with halted := !true, out := [], bad := false }
            rfl (by
              cases tl <;>
                simp only [step, St.keepRet, St.sel, Bool.or_eq_false_iff, Bool.true_and] at hb <;>
                exact hb.2)
          exact ⟨d, fun d' hd _ => h d' hd⟩
      obtain ⟨d, h⟩ := hx
      refine ⟨d, fun d' hd s' ⟨o, e, l⟩ => ?_⟩
      subst e
      have harg : ({ bindArgs pc (s.withOut o) binds (s.withOut o) with
            halted := !pc, out := [], bad := false } : St) =
          { bindArgs pc s binds s with halted := !pc, out := [], bad := false } := by
        rw [bindArgs_out]; rfl
      cases tl <;> simp only [step, harg]
      · exact ⟨(sel_sim s o l (h d' hd)).keepRet _, rfl, rfl, rfl⟩
      · exact ⟨sel_sim s o l (h d' hd), rfl, rfl, rfl⟩
/-- A run with `L` that ends without `bad` is the run with `Os d`, `d` large. -/
theorem runList_cov {Os : Nat → Oracle} {L : Oracle} (H : Cov Os L) :
    ∀ (cs : Cmds) (pc : Bool) (s : St), (runList L pc cs s).bad = false →
      ∃ d, ∀ d', d ≤ d' → ∀ s', Sim s' s → Sim (runList (Os d') pc cs s') (runList L pc cs s)
  | .nil, _, _, _ => ⟨0, fun _ _ _ hs => by simp only [runList]; exact hs⟩
  | .cons c cs, pc, s, hb => by
      simp only [runList] at hb
      obtain ⟨d1, h1⟩ := step_cov H c (pc && !s.halted) s (runList_bad L cs pc _ hb)
      obtain ⟨d2, h2⟩ := runList_cov H cs pc _ hb
      refine ⟨max d1 d2, fun d' hd s' hs => ?_⟩
      simp only [runList, hs.halted]
      exact h2 d' (by omega) _ (h1 d' (by omega) s' hs).1
end

/-! ### Refinement of one oracle by another, and the limit of `oracleN` -/

/-- `O'` answers whatever `O` does. -/
def Ref (O O' : Oracle) : Prop :=
  ∀ g s, s.halted = false → (O g s).bad = false → Sim (O' g s) (O g s)

theorem Ref.run {O O' : Oracle} (h : Ref O O') {cs pc s} (hb : (runList O pc cs s).bad = false) :
    Sim (runList O' pc cs s) (runList O pc cs s) := by
  obtain ⟨d, k⟩ := runList_cov (Os := fun _ => O') (L := O) (fun g s a b => ⟨0, fun _ _ => h g s a b⟩)
    cs pc s hb
  exact k d (Nat.le_refl _) s (Sim.rfl' s)

theorem Ref.trans {A B C : Oracle} (h : Ref A B) (h' : Ref B C) : Ref A C := fun g s a b =>
  have e := h g s a b
  (h' g s a (e.bad.trans b)).trans e

theorem Sim.tidy {a b : St} (n : Nat) (h : Sim a b) : Sim (tidy n a) (tidy n b) := by
  obtain ⟨o, rfl, e⟩ := h; exact ⟨o, rfl, e⟩

theorem oracleN_succ (n nl : Nat) (E : String → Cmds) (d : Nat) :
    Ref (oracleN n nl E d) (oracleN n nl E (d + 1)) := by
  induction d with
  | zero => intro g s _ hb; simp [oracleN, lost] at hb
  | succ d ih =>
    intro g s _ hb
    exact (ih.run (by exact hb)).tidy n

theorem oracleN_mono (n nl : Nat) (E : String → Cmds) {d d' : Nat} (h : d ≤ d') :
    Ref (oracleN n nl E d) (oracleN n nl E d') := by
  induction h with
  | refl => exact fun g s _ _ => Sim.rfl' _
  | step _ ih => exact ih.trans (oracleN_succ _ _ _ _)

open Classical in
/-- The answer at any sufficient depth; `bad` if there is none. -/
noncomputable def limit (n nl : Nat) (E : String → Cmds) : Oracle := fun g s =>
  if h : ∃ d, (oracleN n nl E d g s).bad = false then oracleN n nl E h.choose g s else lost n

theorem limit_eq {n nl : Nat} {E : String → Cmds} {d g s} (hs : s.halted = false)
    (hb : (oracleN n nl E d g s).bad = false) :
    Sim (limit n nl E g s) (oracleN n nl E d g s) := by
  have h : ∃ d, (oracleN n nl E d g s).bad = false := ⟨d, hb⟩
  simp only [limit, dif_pos h]
  rcases Nat.le_total d h.choose with k | k
  · exact oracleN_mono n nl E k g s hs hb
  · exact (oracleN_mono n nl E k g s hs h.choose_spec).symm

theorem limit_cov (n nl : Nat) (E : String → Cmds) : Cov (oracleN n nl E) (limit n nl E) := by
  intro g s hs hb
  by_cases h : ∃ d, (oracleN n nl E d g s).bad = false
  · obtain ⟨d, hd⟩ := h
    exact ⟨d, fun d' hd' => (oracleN_mono n nl E hd' g s hs hd).trans (limit_eq hs hd).symm⟩
  · simp [limit, dif_neg h, lost] at hb

/-- `limit` runs bodies: one more call around a terminating body. -/
theorem limit_step {n nl : Nat} {E : String → Cmds} {g s} (hs : s.halted = false)
    (hb : (runList (limit n nl E) true (E g) (norm n nl s)).bad = false) :
    Sim (limit n nl E g s) (tidy n (runList (limit n nl E) true (E g) (norm n nl s))) := by
  obtain ⟨d, h⟩ := runList_cov (limit_cov n nl E) (E g) true _ hb
  have h1 := h d (Nat.le_refl _) _ (Sim.rfl' _)
  have h2 : (oracleN n nl E (d + 1) g s).bad = false := h1.bad.trans hb
  exact (limit_eq hs h2).trans (h1.tidy n)

end Mcf
