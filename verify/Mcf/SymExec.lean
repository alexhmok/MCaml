import Lean
import Mcf.Sem

/-!
`mc_symexec`: step-wise symbolic execution with SSA-style sharing.

Unfolding `runList` all at once with `simp` produces TREE-shaped terms: a
guarded write `bif pc then new else old` mentions `old`, every later read
copies the whole term, and the cost grows exponentially with program length
(measured: 25 commands of `t54_relu` exhausted memory).

This tactic instead executes ONE command at a time:
1. `rw [runList_cons]` peels the next command off a `runList`;
2. a `simp only` without `runList` normalizes that `step` to an explicit
   `St.mk [v₀, …] [LSt.mk len has val, …] h out` state;
3. every non-atomic component is `generalize`d into a fresh variable with an
   equation hypothesis `vᵢ = e` (SSA form). A storage list's `has`/`val`
   components are FUNCTIONS (`fun j k => …`): they become function
   variables `c` with a POINTWISE equation `hc : ∀ j k, c j k = …`, so the
   state stays atomic and a later read `c x k` can be unfolded on demand.

`mc_finish` then unfolds every read through the pointwise equations (never
inside them, which would copy whole histories), adds Ackermann congruence
facts for the reads of the uninterpreted initial storage, and leaves a
bit-vector problem for `bv_decide`.

All of it is ordinary tactic proof, re-checked by the kernel.
-/
namespace Mcf
open Lean Meta Elab Tactic

theorem runList_cons (O : Oracle) (pc : Bool) (c : Cmd) (cs : Cmds) (s : St) :
    runList O pc (.cons c cs) s = runList O pc cs (step O (pc && !s.halted) c s).st := by
  simp [runList]

theorem runList_nil (O : Oracle) (pc : Bool) (s : St) : runList O pc .nil s = s := by
  simp [runList]

/-- Terms that are already atomic and are left alone. -/
def isAtomic (e : Lean.Expr) : Bool :=
  e.isFVar || e.isConstOf ``Bool.true || e.isConstOf ``Bool.false ||
  e.isAppOf ``OfNat.ofNat || e.isAppOf ``BitVec.ofNat ||
  (e.isApp && e.getAppFn.isFVar)      -- `sc i`, a list read `c x k`

partial def listElems (e : Lean.Expr) : List Lean.Expr :=
  if e.isAppOfArity ``List.cons 3 then e.getArg! 1 :: listElems (e.getArg! 2)
  -- Effect lists are left-nested `xs ++ [e]` chains while stepping.
  else if e.isAppOfArity ``HAppend.hAppend 6 then listElems (e.getArg! 4) ++ listElems (e.getArg! 5)
  else []

/-- Every subterm satisfying `p`, visiting each shared subterm ONCE (goals
    are heavily shared DAGs: a tree walk is exponential). Matched subterms
    are searched further iff `descend`. -/
def collectSubterms (e : Lean.Expr) (p : Lean.Expr → Bool) (descend : Bool := true) :
    MetaM (Array Lean.Expr) := do
  let r ← IO.mkRef (#[] : Array Lean.Expr)
  e.forEach' fun x => do
    if p x then
      r.modify (·.push x)
      return descend
    return true
  r.get

/-- Non-atomic components of every explicit `St.mk` in `e` (values,
    functions and flags). -/
def stateComponents (e : Lean.Expr) : MetaM (Array Lean.Expr) := do
  let mut acc : Array Lean.Expr := #[]
  for s in (← collectSubterms e (·.isAppOfArity ``St.mk 4)) do
    for v in listElems (s.getArg! 0) do
      acc := acc.push v
    for l in listElems (s.getArg! 1) do
      if l.isAppOfArity ``LSt.mk 3 then
        acc := acc.push (l.getArg! 0) |>.push (l.getArg! 1) |>.push (l.getArg! 2)
    acc := acc.push (s.getArg! 2)
    -- The effect list itself is named too (after its entries: minimal
    -- first), so the goal does not grow with the number of effects; simp
    -- and `generalize` walk the whole goal at every step. `mc_finish`
    -- substitutes these names back (`substOutLists`).
    unless (s.getArg! 3).isAppOf ``List.nil do acc := acc.push (s.getArg! 3)
    for o in listElems (s.getArg! 3) do
      -- (guard, text, values)
      if o.isAppOfArity ``Prod.mk 4 then
        acc := acc.push (o.getArg! 2)
        let rest := o.getArg! 3
        if rest.isAppOfArity ``Prod.mk 4 then
          for v in listElems (rest.getArg! 3) do acc := acc.push v
  return acc.filter (fun x => !isAtomic x && !x.hasLooseBVars)

/-- Pointwise form of `h : (fun xs => body) = c` (or `c = fun …`):
    `∀ xs, c xs = body`. -/
def pointwise (h : FVarId) : TacticM FVarId := withMainContext do
  let ty ← instantiateMVars (← h.getType)
  let some (_, a, b) := ty.eq? | throwError "pointwise: not an equation {ty}"
  let (lam, c, lamOnLeft) := if a.isLambda then (a, b, true) else (b, a, false)
  unless lam.isLambda && c.isFVar do throwError "pointwise: unexpected {ty}"
  let g ← getMainGoal
  let (newTy, prf) ← lambdaTelescope lam fun xs body => do
    -- congrFun^n h xs : lam xs = c xs (or c xs = lam xs)
    let mut p0 := mkFVar h
    for x in xs do p0 ← mkCongrFun p0 x
    let p ← if lamOnLeft then mkEqSymm p0 else pure p0
    let eqTy ← mkEq (mkAppN c xs) body
    pure (← mkForallFVars xs eqTy, ← mkLambdaFVars xs (← mkExpectedTypeHint p eqTy))
  let name := (← h.getUserName).appendAfter "_pw"
  let g1 ← g.assert (`hc ++ name) newTy prf
  let (hc, g2) ← g1.intro1P
  let g3 ← g2.clear h
  replaceMainGoal [g3]
  return hc

/-- `(fun xs => body, proof : (fun xs => body) = c)` from a pointwise
    equation `hc : ∀ xs, c xs = body`. -/
def lamEqOf (hc : FVarId) : MetaM (Lean.Expr × Lean.Expr) := do
  let ty ← instantiateMVars (← hc.getType)
  forallTelescope ty fun xs eq => do
    let some (_, _, body) := eq.eq? | throwError "lamEqOf: not an equation {eq}"
    -- p : body = c xs, then one `funext` per argument, innermost first.
    let mut p ← mkEqSymm (mkAppN (mkFVar hc) xs)
    for i in (List.range xs.size).reverse do
      p ← mkFunExt (← mkLambdaFVars #[xs[i]!] p)
    return (← mkLambdaFVars xs body, p)

/-- Hash-consing cache for `generalizeState`: a component already named by
    an earlier step maps to a proof of `component = variable`. -/
abbrev GenCache := Std.HashMap Lean.Expr Lean.Expr

/-- Generalize all non-atomic state components in the main goal. A
    component that an earlier step already named (structurally equal, see
    `GenCache`) is rewritten to that name instead of getting a fresh one:
    the reference and the candidate then share every common subcomputation,
    and their final states are syntactically equal wherever they agree (a
    32-bit multiplication compared bit by bit is a hard SAT problem; two
    occurrences of one variable are not). -/
def generalizeState (cache : GenCache) : TacticM GenCache := do
  -- 0. Eta-reduce function components (`fun j k => c j k` is `c`; a
  --    conditional write under a false path condition leaves such terms).
  do
    let g ← getMainGoal
    let ty ← instantiateMVars (← g.getType)
    let etas := (← stateComponents ty).filter fun c => c.isLambda && c.eta != c
    unless etas.isEmpty do
      let ty' := ty.replace fun x => if x.isLambda && etas.contains x then some x.eta else none
      replaceMainGoal [← g.replaceTargetDefEq ty']
  -- 1. Rewrite known components to their names until none is left.
  let mut changed := true
  while changed do
    changed := false
    let g ← getMainGoal
    let ty ← instantiateMVars (← g.getType)
    let comps ← stateComponents ty
    let mut seen : Std.HashSet Lean.Expr := {}
    for c in comps do
      if seen.contains c then continue
      seen := seen.insert c
      if let some prf := cache.get? c then
        let g ← getMainGoal
        let r ← g.withContext do
          let r ← g.rewrite (← instantiateMVars (← g.getType)) prf
          g.replaceTargetEq r.eNew r.eqProof
        replaceMainGoal [r]
        changed := true
  -- 2. Name the remaining components, INNERMOST FIRST: a component that
  --    contains another (the halted flag `c` inside a slot's `bif c …`) is
  --    named after the inner one, so its defining equation states it in
  --    the form later steps produce (with the inner one's variable). The
  --    equations are the cache keys, so they must be in that form.
  let mut cache := cache
  let mut rounds := 0
  while true do
    rounds := rounds + 1
    let g ← getMainGoal
    let ty ← instantiateMVars (← g.getType)
    let comps ← stateComponents ty
    let mut uniq : Array Lean.Expr := #[]
    for c in comps do
      unless uniq.contains c do uniq := uniq.push c
    if uniq.isEmpty then break
    -- Minimal components: no other component occurs inside.
    let minimal := uniq.filter fun c =>
      !(uniq.any fun d => d != c && (c.find? (· == d)).isSome)
    let pick := if minimal.isEmpty then uniq else minimal
    -- `hName?` keeps the defining equation as a hypothesis; without it
    -- `generalize` forgets what `x` stands for (sound but useless).
    let mut args : Array GeneralizeArg := #[]
    for e in pick do
      args := args.push { expr := e, xName? := some (← mkFreshUserName `v),
                          hName? := some (← mkFreshUserName `hv) }
    -- `generalize` introduces the variables, then the equations `e = x`.
    let (fvars, g') ← g.generalize args (transparency := .reducible)
    replaceMainGoal [g']
    for i in [0:pick.size] do
      if pick[i]!.isLambda then
        -- Function components: replace `h : (fun j k => …) = c` by its
        -- pointwise form (a rewrite rule for applications only).
        let hc ← pointwise fvars[pick.size + i]!
        let (lam, prf) ← withMainContext (lamEqOf hc)
        cache := cache.insert lam prf
      else
        cache := cache.insert pick[i]! (mkFVar fvars[pick.size + i]!)
    if rounds > 64 then break
  return cache

/-! Proof-carrying copies of core's `Bool` simp lemmas. Most of those are
    `rfl` theorems, which `simp` applies as definitional rewrites with NO
    proof term, leaving the kernel to re-check the equality. The kernel
    compares `bif true then R else x` with `R = bif c then a else b` by
    their arguments first, i.e. `true` with `c = BitVec.sle a b`, unfolds
    that to `Nat.ble … 4294967296` and recurses on the literal one `succ`
    at a time ("(kernel) deep recursion detected", `within_f`; slow kernel
    checks elsewhere). Proved with `rw`, these are not `rfl` theorems, so
    `simp` records an explicit rewrite. -/
theorem true_and_p (b : Bool) : (true && b) = b := by rw [Bool.true_and]
theorem and_true_p (b : Bool) : (b && true) = b := by rw [Bool.and_true]
theorem false_and_p (b : Bool) : (false && b) = false := by rw [Bool.false_and]
theorem and_false_p (b : Bool) : (b && false) = false := by rw [Bool.and_false]
theorem not_false_p : (!false) = true := by rw [Bool.not_false]
theorem not_true_p : (!true) = false := by rw [Bool.not_true]
theorem true_or_p (b : Bool) : (true || b) = true := by rw [Bool.true_or]
theorem or_true_p (b : Bool) : (b || true) = true := by rw [Bool.or_true]
theorem false_or_p (b : Bool) : (false || b) = b := by rw [Bool.false_or]
theorem or_false_p (b : Bool) : (b || false) = b := by rw [Bool.or_false]
theorem cond_true_p {α : Type} (a b : α) : (bif true then a else b) = a := by rw [Bool.cond_true]
theorem cond_false_p {α : Type} (a b : α) : (bif false then a else b) = b := by rw [Bool.cond_false]

/-- The simp set that evaluates one `step` (never unfolds `runList`). -/
syntax "mc_step_simp" : tactic
macro_rules
  | `(tactic| mc_step_simp) => `(tactic|
      simp only [step, opStep, St.get, St.setIf, St.list, St.setList, getAt, setAt, getL, setL,
        applyOp, divLike, lit, evalCond, condsOf, holds, allHold, initHold, lastHold,
        applyStores, bindArgs, fdiv, fmod, St.sel, selSc, selLs, St.haltedTo_mk, St.orHalted_mk,
        sread, swrite, pathExists, locIdx, locOk, normIdx, nidx, inRange,
        LSt.write, LSt.wfield, LSt.append, LSt.del, LSt.reset, Elt.has, Elt.val,
        lookupF, Lit.toElt, litHas, litVal, List.map_cons, List.map_nil, List.length_cons,
        List.length_nil,
        true_and_p, and_true_p, false_and_p, and_false_p,
        not_false_p, not_true_p, true_or_p, or_true_p,
        false_or_p, or_false_p, cond_true_p, cond_false_p,
        Nat.reduceAdd, Nat.reduceBEq, BitVec.reduceOfInt, BitVec.reduceOfNat,
        BitVec.reduceAdd, BitVec.reduceSLT, BitVec.reduceSLE, BitVec.reduceBEq, BitVec.add_assoc, BitVec.add_zero,
        beq_self_eq_true,
        List.nil_append, List.append_nil, List.map_append])

/-- Debug trace: one line per executed command, appended to the file
    `$MCF_DEBUG_LOG` if set (Lean holds a command's own output until the
    command ends, so a hung proof would show nothing). -/
def dbgLog (msg : String) : IO Unit := do
  if let some p ← IO.getEnv "MCF_DEBUG_LOG" then
    let h ← IO.FS.Handle.mk p .append
    h.putStrLn msg
    h.flush

/-- An innermost `runList pc cs s` with an explicit `cs` (`.cons`/`.nil`)
    whose state `s` contains no `runList`: callee bodies run before the
    caller continues. -/
def innermostRun? (e : Lean.Expr) : MetaM (Option Lean.Expr) := do
  let isRun (x : Lean.Expr) : Bool := x.isAppOfArity ``runList 4
  let cands ← collectSubterms e isRun
  for x in cands do
    -- (`collectSubterms` visits shared subterms once; `Expr.find?` would
    -- walk the state as a tree, exponential in the nesting of calls.)
    if (← collectSubterms (x.getArg! 3) isRun (descend := false)).isEmpty then
      return some x
  return none

/-- Rewrite one `runList` step (or the end of a list) at exactly instance `r`. -/
def stepAt (r : Lean.Expr) : TacticM Unit := withMainContext do
  let g ← getMainGoal
  let o := r.getArg! 0
  let pc := r.getArg! 1
  let cs := r.getArg! 2
  let st := r.getArg! 3
  let eq ← if cs.isAppOf ``Cmds.nil then mkAppM ``runList_nil #[o, pc, st]
    else mkAppM ``runList_cons #[o, pc, cs.getArg! 0, cs.getArg! 1, st]
  let res ← g.rewrite (← g.getType) eq
  let g' ← g.replaceTargetEq res.eNew res.eqProof
  replaceMainGoal (g' :: res.mvarIds)

def symexecLoop (maxSteps : Nat) : TacticM Unit := do
  let mut fuel := maxSteps
  -- Name the initial state first: otherwise the first command executed
  -- inlines (beta-reduces) initial components such as the storage lists'
  -- `fun j k => …` cells, while the other program, still at its start, gets
  -- them named, and the two never match.
  let mut cache : GenCache ← if (← getGoals).isEmpty then pure {} else generalizeState {}
  while fuel > 0 do
    fuel := fuel - 1
    if (← getGoals).isEmpty then return
    let tr ← IO.monoMsNow
    let dbg := (← IO.getEnv "MCF_DEBUG_LOG").isSome
    let tgt ← instantiateMVars (← getMainTarget)
    let some r ← withMainContext (innermostRun? tgt) | return
    -- A program chain constant (`ref_7`): unfold it ONE level.
    let cs := r.getArg! 2
    if cs.isConst && !cs.isConstOf ``Cmds.nil then
      let some cs' ← withMainContext (unfoldDefinition? cs) | throwError "mc_symexec: cannot unfold {cs}"
      let g ← getMainGoal
      let r' := mkApp4 (r.getAppFn) (r.getArg! 0) (r.getArg! 1) cs' (r.getArg! 3)
      let tgt' := tgt.replace fun x => if x == r then some r' else none
      replaceMainGoal [← g.replaceTargetDefEq tgt']
      continue
    unless cs.isAppOf ``Cmds.cons || cs.isAppOf ``Cmds.nil do
      throwError "mc_symexec: unexpected program term {cs}"
    stepAt r
    let t0 ← IO.monoMsNow
    try evalTactic (← `(tactic| mc_step_simp)) catch _ => pure ()
    -- Both sides became syntactically equal: `simp` closed the goal.
    if (← getGoals).isEmpty then return
    let t1 ← IO.monoMsNow
    cache ← generalizeState cache
    let t2 ← IO.monoMsNow
    if dbg then
      dbgLog s!"step {← ppExpr (if cs.isAppOf ``Cmds.cons then cs.getArg! 0 else cs)}: rw {t0 - tr}ms simp {t1 - t0}ms gen {t2 - t1}ms"
  if maxSteps ≥ 100000 then throwError "mc_symexec: out of fuel"

elab "mc_symexec" : tactic => symexecLoop 100000
elab "mc_symexec_n " n:num : tactic => symexecLoop n.getNat

/-- Is `e` an application of one of the initial-storage functions? Returns
    (head, root, index, field). -/
def initRead? (heads : Array FVarId) (e : Lean.Expr) : Option (FVarId × Lean.Expr × Lean.Expr × Lean.Expr) :=
  if e.getAppNumArgs == 3 && e.getAppFn.isFVar && heads.contains e.getAppFn.fvarId! then
    some (e.getAppFn.fvarId!, e.getArg! 0, e.getArg! 1, e.getArg! 2)
  else none

/-- Run `simp only` (theorems/definitions by name, plus the given local
    hypotheses as rewrite rules) at `targets` and the goal. -/
def simpWith (consts : Array Name) (simprocNames : Array Name) (hyps : Array FVarId)
    (targets : Array FVarId) : TacticM Unit := do
  let g ← getMainGoal
  g.withContext do
    let env ← getEnv
    let mut thms : SimpTheorems := {}
    for n in consts do
      match env.find? n with
      | some (.thmInfo _) => thms ← thms.addConst n
      | some _ => thms ← thms.addDeclToUnfold n
      | none => throwError "simpWith: unknown constant {n}"
    for h in hyps do
      thms ← thms.add (.fvar h) #[] (mkFVar h)
    let mut procs : Simprocs := {}
    for n in simprocNames do procs ← procs.add n (post := true)
    let ctx ← Simp.mkContext (config := { failIfUnchanged := false }) (simpTheorems := #[thms])
      (congrTheorems := ← getSimpCongrTheorems)
    let (res, _) ← simpGoal g ctx #[procs] (fvarIdsToSimp := targets)
    match res with
    | none => replaceMainGoal []
    | some (_, g') => replaceMainGoal [g']

def finishConsts : Array Name := #[``getAt, ``getL, ``St.get, ``St.list, ``cellEq, ``fieldEq,
  ``fieldsEq, ``inRange, ``List.cons.injEq, ``Prod.mk.injEq, ``and_true, ``true_and,
  ``true_and_p, ``and_true_p, ``false_and_p, ``and_false_p,
  ``not_false_p, ``not_true_p, ``true_or_p, ``or_true_p,
  ``false_or_p, ``or_false_p, ``cond_true_p, ``cond_false_p, ``beq_self_eq_true,
  ``eq_self_iff_true, ``and_self, ``true_and, ``and_true, ``List.nil_eq, ``List.cons.injEq,
  -- Effect lists: `mc_step_simp` leaves them as left-nested `xs ++ [e]`
  -- chains (re-normalizing to a literal list at every effect made each step
  -- linear in the number of effects so far); normalized once here.
  ``List.append_assoc, ``List.cons_append, ``List.nil_append, ``List.append_nil,
  ``List.map_append, ``List.map_cons, ``List.map_nil]

def finishProcs : Array Name := #[``Nat.reduceBEq, ``Nat.reduceEqDiff]

/-- Split `A ∧ B` goals and introduce `A → B` premises, recursively. -/
partial def splitGoal : TacticM Unit := do
  let rec go (g : MVarId) : MetaM (List MVarId) := do
    let t ← whnfR (← instantiateMVars (← g.getType))
    if t.isAppOfArity ``And 2 then
      let gs ← g.apply (mkConst ``And.intro)
      return (← gs.mapM go).flatten
    else if t.isArrow then
      if ← isProp t.bindingDomain! then
        let (_, g') ← g.intro1P
        go g'
      else return [g]
    else return [g]
  let gs ← getGoals
  setGoals (← gs.mapM fun g => go g).flatten

/-- Substitute every defining equation `e = v` (from `generalize`) with
    `pick e v`, until none is left. -/
def substDefs (pick : Lean.Expr → Lean.Expr → MetaM Bool) : TacticM Unit := do
  let mut changed := true
  while changed do
    changed := false
    let g ← getMainGoal
    let cands ← g.withContext do
      let mut out := #[]
      for d in ← getLCtx do
        if d.isImplementationDetail then continue
        let t ← instantiateMVars d.type
        if let some (_, lhs, rhs) := t.eq? then
          if rhs.isFVar && !lhs.containsFVar rhs.fvarId! then
            if (← rhs.fvarId!.getUserName).toString.startsWith "v" then
              if (← pick lhs rhs) then out := out.push d.fvarId
      return out
    for h in cands do
      let g ← getMainGoal
      let ok ← g.withContext do
        return (← getLCtx).contains h
      unless ok do continue
      try
        let g' ← substCore g h (symm := true) (tryToSkip := true)
        replaceMainGoal [g'.2]
        changed := true
      catch _ => pure ()

/-- Put the named effect lists (see `stateComponents`) back. -/
def substOutLists : TacticM Unit :=
  substDefs fun _ v => return (← inferType v).isAppOf ``List

/-- Eliminate every defining equation `e = v` whose `e` is atomic (a
    variable, a literal, an uninterpreted read like `sc 3`). -/
def substTrivial : TacticM Unit := do
  let mut changed := true
  while changed do
    changed := false
    let g ← getMainGoal
    let cands ← g.withContext do
      let mut out := #[]
      for d in ← getLCtx do
        if d.isImplementationDetail then continue
        let t ← instantiateMVars d.type
        if let some (_, lhs, rhs) := t.eq? then
          if rhs.isFVar && isAtomic lhs && !lhs.containsFVar rhs.fvarId! then
            if (← rhs.fvarId!.getUserName).toString.startsWith "v" then
              out := out.push d.fvarId
      return out
    for h in cands do
      let g ← getMainGoal
      let ok ← g.withContext do
        return (← getLCtx).contains h
      unless ok do continue
      try
        let g' ← substCore g h (symm := true) (tryToSkip := true)
        replaceMainGoal [g'.2]
        changed := true
      catch _ => pure ()

/-- Keep only the hypotheses in the goal's cone of influence. A defining
    equation `e = v` (from `generalize`; `v` a variable) is kept iff `v` is
    relevant, and then makes `e`'s variables relevant; any other hypothesis
    is kept iff it mentions a relevant variable (and then makes all of its
    variables relevant). Iterates to a fixed point; clears the rest. -/
def pruneHyps : TacticM Unit := withMainContext do
  let g ← getMainGoal
  let ctx ← getLCtx
  let fvarsOf (e : Lean.Expr) : Std.HashSet FVarId :=
    (Lean.collectFVars {} e).fvarIds.foldl (init := {}) fun acc x => acc.insert x
  let mut hyps : Array (FVarId × Option FVarId × Std.HashSet FVarId) := #[]
  for d in ctx do
    if d.isImplementationDetail then continue
    unless (← isProp d.type) do continue
    let t ← instantiateMVars d.type
    -- defining equation?
    let mut defd : Option FVarId := none
    if let some (_, _, rhs) := t.eq? then
      if rhs.isFVar then
        -- (nested: a `←` inside `&&` would run before the test)
        if (← rhs.fvarId!.getUserName).toString.startsWith "v" then
          defd := some rhs.fvarId!
    let vars := match defd, t.eq? with
      | some _, some (_, lhs, _) => fvarsOf lhs
      | _, _ => fvarsOf t
    hyps := hyps.push (d.fvarId, defd, vars)
  let mut rel : Std.HashSet FVarId := fvarsOf (← instantiateMVars (← g.getType))
  let mut kept : Std.HashSet FVarId := {}
  let mut changed := true
  while changed do
    changed := false
    for (h, defd, vars) in hyps do
      if kept.contains h then continue
      let take := match defd with
        | some v => rel.contains v
        | none => vars.toList.any rel.contains
      if take then
        kept := kept.insert h
        changed := true
        for x in vars do rel := rel.insert x
        if let some v := defd then rel := rel.insert v
  let drop := hyps.filterMap fun (h, _, _) => if kept.contains h then none else some h
  let g' ← g.tryClearMany drop
  replaceMainGoal [g']

/-- Finish: unfold list reads, simplify the residual goal, add Ackermann
    facts for the initial-storage reads. Leaves a goal for `bv_decide`. -/
elab "mc_finish" : tactic => do
  -- 0. Effect lists were named while stepping: compare them entry by entry.
  substOutLists
  -- 1. Unfold reads everywhere except inside the pointwise equations.
  withMainContext do
    let ctx ← getLCtx
    let mut pw : Array FVarId := #[]
    let mut targets : Array FVarId := #[]
    for d in ctx do
      if d.isImplementationDetail then continue
      if (d.userName.toString).startsWith "hc" then
        pw := pw.push d.fvarId
      else if (← isProp d.type) then
        targets := targets.push d.fvarId
    simpWith finishConsts finishProcs pw targets
  if (← getGoals).isEmpty then return
  -- 2. Ackermann: equal indices ⇒ equal initial-storage reads.
  withMainContext do
    let ctx ← getLCtx
    -- The initial-storage functions `ih : Nat → Val → Nat → Bool` and
    -- `iv : Nat → Val → Nat → Val` (found by type: `intro` names are hygienic).
    let bv32 := mkApp (mkConst ``BitVec) (mkNatLit 32)
    let nat := mkConst ``Nat
    let tyH ← mkArrow nat (← mkArrow bv32 (← mkArrow nat (mkConst ``Bool)))
    let tyV ← mkArrow nat (← mkArrow bv32 (← mkArrow nat bv32))
    let mut heads : Array FVarId := #[]
    for d in ctx do
      if d.isImplementationDetail then continue
      let t ← instantiateMVars d.type
      if (← isDefEq t tyH) || (← isDefEq t tyV) then heads := heads.push d.fvarId
    let mut reads : Array Lean.Expr := #[]
    let mut exprs : Array Lean.Expr := #[← instantiateMVars (← getMainTarget)]
    for d in ctx do
      if !d.isImplementationDetail && (← isProp d.type) then
        exprs := exprs.push (← instantiateMVars d.type)
    for e in exprs do
      for x in ← collectSubterms e (fun x => (initRead? heads x).isSome && !x.hasLooseBVars) do
        unless reads.contains x do reads := reads.push x
    let mut goal ← getMainGoal
    let mut n := 0
    for i in [0:reads.size] do
      for k in [i+1:reads.size] do
        let some (h1, r1, x1, f1) := initRead? heads reads[i]! | continue
        let some (h2, r2, x2, f2) := initRead? heads reads[k]! | continue
        unless h1 == h2 && r1 == r2 && f1 == f2 do continue
        -- x1 = x2 → read1 = read2
        let ty ← mkArrow (← mkEq x1 x2) (← mkEq reads[i]! reads[k]!)
        -- proof: `intro h; rw [h]`
        let mv ← mkFreshExprMVar ty
        let (hx, mv') ← mv.mvarId!.intro1
        mv'.withContext do
          let ok ← (do let r ← mv'.rewrite (← mv'.getType) (mkFVar hx); let mv'' ← mv'.replaceTargetEq r.eNew r.eqProof; mv''.refl; pure true) <|> pure false
          unless ok do throwError "mc_finish: Ackermann fact failed"
        goal ← goal.assert (Name.mkSimple s!"hack{n}") ty (← instantiateMVars mv)
        n := n + 1
    let (_, g') ← goal.introNP n
    replaceMainGoal [g']
  -- 3. Substitute away trivial definitions (`x = v`, `5#32 = v`, `sc 3 = v`):
  --    they only cost hypotheses.
  substTrivial
  -- 4. Split the goal into its conjuncts (premises of an implication are
  --    introduced first) and give each its own cone of influence: one big
  --    `bv_decide` problem is reflected as ONE closed term, which Lean fails
  --    to compile past a few thousand hypotheses.
  splitGoal
  let gs ← getGoals
  let mut out := #[]
  for g in gs do
    setGoals [g]
    pruneHyps
    out := out ++ (← getGoals)
  setGoals out.toList

end Mcf
