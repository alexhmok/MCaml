import Mcf.Sem

/-
  `norm` (Mcf/Sem.lean) rebuilds a callee's entry state from its reads, so
  that `BodyRel`'s arbitrary state `mkSt …` covers it. Here: on every state a
  run reaches, that only clears the `halted` flag, the effect log and the
  result slot (0 anyway while a function runs: only `return` writes it), as a
  call does (`oracleN_step`). The reason is that no command changes the
  number of slots or lists.
-/
namespace Mcf

/-- `s` has `n` slots and `nl` lists. -/
def Good (n nl : Nat) (s : St) : Prop := s.sc.length = n ∧ s.ls.length = nl

theorem initSlots_getAt (pre l : List Val) :
    initSlots (getAt (pre ++ l)) pre.length l.length = l := by
  induction l generalizing pre with
  | nil => rfl
  | cons x xs ih =>
    have h : getAt (pre ++ x :: xs) pre.length = x := by
      induction pre with
      | nil => rfl
      | cons _ _ ih' => simpa using ih'
    have := ih (pre ++ [x])
    simp only [List.append_assoc, List.singleton_append, List.length_append,
      List.length_singleton] at this
    simp only [List.length_cons, initSlots, h, this]

theorem mkLs_getL (pre l : List LSt) :
    mkLs (fun r => (getL (pre ++ l) r).len) (fun r => (getL (pre ++ l) r).has)
      (fun r => (getL (pre ++ l) r).val) pre.length l.length = l := by
  induction l generalizing pre with
  | nil => rfl
  | cons x xs ih =>
    have h : getL (pre ++ x :: xs) pre.length = x := by
      induction pre with
      | nil => rfl
      | cons _ _ ih' => simpa using ih'
    have := ih (pre ++ [x])
    simp only [List.append_assoc, List.singleton_append, List.length_append,
      List.length_singleton] at this
    simp only [List.length_cons, mkLs, h, this]

theorem norm_eq {n nl : Nat} {s : St} (h : Good n nl s) (h0 : getAt s.sc 0 = 0) :
    norm n nl s = ⟨s.sc, s.ls, false, []⟩ := by
  obtain ⟨rfl, rfl⟩ := h
  have h1 := initSlots_getAt [] s.sc
  have he : entry (getAt s.sc) = getAt s.sc := by
    funext k
    cases k with
    | zero => exact h0.symm
    | succ _ => rfl
  have h2 := mkLs_getL [] s.ls
  simp only [List.nil_append, List.length_nil] at h1 h2
  simp only [norm, mkSt, he, h1, h2]

theorem setAt_length (pc : Bool) (l : List Val) (k : Nat) (v : Val) :
    (setAt pc l k v).length = l.length := by
  induction l generalizing k with
  | nil => rfl
  | cons _ _ ih => cases k <;> simp [ih]

theorem setL_length (l : List LSt) (k : Nat) (v : LSt) : (setL l k v).length = l.length := by
  induction l generalizing k with
  | nil => rfl
  | cons _ _ ih => cases k <;> simp [ih]

theorem selSc_length (pc : Bool) (rs : List Val) (i : Nat) (l : List Val) :
    (selSc pc rs i l).length = l.length := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]

theorem selLs_length (pc : Bool) (rs : List LSt) (i : Nat) (l : List LSt) :
    (selLs pc rs i l).length = l.length := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]

variable {n nl : Nat}

theorem Good.setIf {s : St} (h : Good n nl s) (pc k v) : Good n nl (s.setIf pc k v) :=
  ⟨by simp only [St.setIf, setAt_length]; exact h.1, h.2⟩

theorem Good.setList {s : St} (h : Good n nl s) (r l) : Good n nl (s.setList r l) :=
  ⟨h.1, by simp only [St.setList, setL_length]; exact h.2⟩

theorem Good.sel {s : St} (h : Good n nl s) (pc r) : Good n nl (St.sel pc r s) :=
  ⟨by simp only [St.sel, selSc_length]; exact h.1, by simp only [St.sel, selLs_length]; exact h.2⟩

theorem Good.keepRet {s : St} (hn : 0 < n) (h : Good n nl s) (v) : Good n nl (s.keepRet v) := by
  refine ⟨?_, h.2⟩
  have := h.1
  simp only [St.keepRet, List.length_cons, List.length_drop]
  omega

theorem Good.swrite {s : St} (h : Good n nl s) (g p v) : Good n nl (Mcf.swrite g s p v) := by
  unfold Mcf.swrite
  split <;> exact h.setList _ _

theorem Good.applyStores (fire r ok) : ∀ (subs : List Sub) {s : St}, Good n nl s →
    Good n nl (Mcf.applyStores fire r ok subs s)
  | [], _, h => h
  | .storeResult _ :: rest, _, h => Good.applyStores fire r ok rest (h.setIf _ _ _)
  | .storeSuccess _ :: rest, _, h => Good.applyStores fire r ok rest (h.setIf _ _ _)
  | .storeElem _ _ :: rest, _, h => Good.applyStores fire r ok rest (h.swrite _ _ _)
  | .cond _ _ :: rest, _, h => Good.applyStores fire r ok rest h

theorem Good.bindArgs (pc src) : ∀ (bs : List (Nat × Nat)) {s : St}, Good n nl s →
    Good n nl (Mcf.bindArgs pc src bs s)
  | [], _, h => h
  | (_, _) :: rest, _, h => Good.bindArgs pc src rest (h.setIf _ _ _)

theorem Good.opStep {s : St} (h : Good n nl s) (pc d o k) : Good n nl (Mcf.opStep pc d o k s).st := by
  cases o
  case swap => exact (h.setIf _ _ _).setIf _ _ _
  all_goals exact h.setIf _ _ _

mutual
/-- No command changes the number of slots or lists. -/
theorem step_good (O : Oracle) (hn : 0 < n) : ∀ (c : Cmd) (pc : Bool) (s : St), Good n nl s →
    Good n nl (step O pc c s).st
  | .set _ _, _, _, h => by simp only [step]; exact h.setIf _ _ _
  | .add _ _, _, _, h => by simp only [step]; exact h.setIf _ _ _
  | .remove _ _, _, _, h => by simp only [step]; exact h.setIf _ _ _
  | .get _, _, _, h => by simp only [step]; exact h
  | .op _ _ _, _, _, h => by simp only [step]; exact h.opStep _ _ _ _
  | .exec _ c, _, s, h => by
      simp only [step]; exact Good.applyStores _ _ _ _ (step_good O hn c _ s h)
  | .test _, _, _, h => by simp only [step]; exact Good.applyStores _ _ _ _ h
  | .ret _, _, _, h => by simp only [step]; exact h.setIf _ _ _
  | .retRun c, pc, s, h => by simp only [step]; exact (step_good O hn c pc s h).setIf _ _ _
  | .retCall c, pc, s, h => by simp only [step]; exact step_good O hn c pc s h
  | .call _ false binds body, pc, s, h => by
      simp only [step]
      have h' := runList_good O hn body pc { Mcf.bindArgs pc s binds s with halted := false }
        (Good.bindArgs pc s binds h)
      exact Good.keepRet hn (s := St.haltedTo s.halted _) h' _
  | .call _ true binds body, pc, s, h => by
      simp only [step]
      exact runList_good O hn body pc { Mcf.bindArgs pc s binds s with halted := false }
        (Good.bindArgs pc s binds h)
  | .rcall _ false _, _, _, h => by simp only [step]; exact Good.keepRet hn (h.sel _ _) _
  | .rcall _ true _, _, _, h => by simp only [step]; exact h.sel _ _
  | .sget _, _, _, h => by simp only [step]; exact h
  | .sset _ _, _, _, h => by simp only [step]; exact h.setList _ _
  | .sappend _ _, _, _, h => by simp only [step]; exact h.setList _ _
  | .sremove _ _, _, _, h => by simp only [step]; exact h.setList _ _
  | .effect _ _, _, _, h => by simp only [step]; exact h

theorem runList_good (O : Oracle) (hn : 0 < n) : ∀ (cs : Cmds) (pc : Bool) (s : St), Good n nl s →
    Good n nl (runList O pc cs s)
  | .nil, _, _, h => by simp only [runList]; exact h
  | .cons c cs, pc, s, h => by
      simp only [runList]; exact runList_good O hn cs pc _ (step_good O hn c _ s h)
end

/-- The entry state of a run is `Good`, hence so is every state it reaches
    (`step_good`), and a call from it runs the callee's body on the caller's
    own slots and lists. -/
theorem run_good (O : Oracle) (hn : 0 < n) (p : Cmds) (I : Init) : Good n nl (run O n nl p I) := by
  refine runList_good O hn p true _ ⟨?_, ?_⟩
  · show (initSlots I.sc 0 n).length = n
    generalize 0 = i
    clear hn
    induction n generalizing i with
    | zero => rfl
    | succ _ ih => simp [ih]
  · show (initLs I 0 nl).length = nl
    generalize 0 = i
    induction nl generalizing i with
    | zero => rfl
    | succ _ ih => simp [ih]

/-- A call that happens, from a state of a run, runs the callee's body on the
    caller's own slots and lists; its caller gets all of the result but the
    `halted` flag, which `St.sel` would drop anyway (`sel_halted`). -/
theorem oracleN_step (hn : 0 < n) (E : String → Cmds) (d : Nat) (g : String) {s : St}
    (h : Good n nl s) (hs : s.halted = false)
    (h0 : getAt s.sc 0 = 0) :
    oracleN n nl E (d + 1) g s =
      St.haltedTo false (runList (oracleN n nl E d) true (E g) ⟨s.sc, s.ls, false, []⟩) := by
  have hg : Good n nl (runList (oracleN n nl E d) true (E g) ⟨s.sc, s.ls, false, []⟩) :=
    runList_good _ hn _ _ _ h
  have h1 := initSlots_getAt [] (runList (oracleN n nl E d) true (E g) ⟨s.sc, s.ls, false, []⟩).sc
  simp only [List.nil_append, List.length_nil, hg.1] at h1
  simp only [oracleN, hs, Bool.cond_false, norm_eq h h0, tidy, h1, St.haltedTo]

theorem sel_halted (pc b : Bool) (r s : St) : St.sel pc (St.haltedTo b r) s = St.sel pc r s := rfl

theorem selSc_false (rs : List Val) (i : Nat) (l : List Val) : selSc false rs i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]

theorem selLs_false (rs : List LSt) (i : Nat) (l : List LSt) : selLs false rs i l = l := by
  induction l generalizing i with
  | nil => rfl
  | cons _ _ ih => simp [ih]

/-- A call that is gated off leaves its caller's state alone. -/
theorem oracleN_gated (E : String → Cmds) (d : Nat) (g : String) (s s' : St)
    (h : s'.halted = true) : St.sel false (oracleN n nl E d g s') s = s := by
  cases d <;> simp [oracleN, h, lost, St.sel, selSc_false, selLs_false]

end Mcf
