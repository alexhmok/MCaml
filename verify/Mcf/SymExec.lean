import Lean
import Std.Tactic.BVDecide
import Mcf.Sem
import Mcf.Attr
import Mcf.Dead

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

/-- An oracle application `O g (St.mk …)` (the only function variable
    applied to an explicit state). -/
def isOracleApp (x : Lean.Expr) : Bool :=
  x.getAppNumArgs == 2 && x.getAppFn.isFVar && (x.getArg! 1).isAppOfArity ``St.mk 6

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
  for s in (← collectSubterms e (·.isAppOfArity ``St.mk 6)) do
    for v in listElems (s.getArg! 0) do
      acc := acc.push v
    for l in listElems (s.getArg! 1) do
      if l.isAppOfArity ``LSt.mk 3 then
        acc := acc.push (l.getArg! 0) |>.push (l.getArg! 1) |>.push (l.getArg! 2)
    acc := acc.push (s.getArg! 2) |>.push (s.getArg! 4) |>.push (s.getArg! 5)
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
        if rest.isAppOfArity ``Ev.eff 2 then
          for v in listElems (rest.getArg! 1) do acc := acc.push v
  -- Oracle results `O g (St.mk …)` are named as a whole (first: every
  -- component of the caller's state after the call contains one), so the
  -- components read a variable instead of carrying the callee's whole
  -- entry state; that made each later `generalize` cost seconds.
  let orc ← collectSubterms e isOracleApp
  return (acc.filter (fun x => !isAtomic x && !x.hasLooseBVars)) ++
    orc.filter (!·.hasLooseBVars)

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

/-- Debug trace: one line per executed command, appended to the file
    `$MCF_DEBUG_LOG` if set (Lean holds a command's own output until the
    command ends, so a hung proof would show nothing). -/
def dbgLog (msg : String) : IO Unit := do
  if let some p ← IO.getEnv "MCF_DEBUG_LOG" then
    let h ← IO.FS.Handle.mk p .append
    h.putStrLn s!"[{← IO.monoMsNow}] {msg}"
    h.flush

/-- Hash-consing cache for `generalizeState`: a component already named by
    an earlier step maps to a proof of `component = variable`. -/
abbrev GenCache := Std.HashMap Lean.Expr Lean.Expr

/-- `generalize` by SYNTACTIC matching: `es` (none containing another)
    become fresh variables `xs` with equations `es[i] = xs[i]`, in that
    order (variables first). `MVarId.generalize` abstracts with `isDefEq`
    against every subterm of the goal with a matching head, which costs
    seconds once a state has a hundred same-headed components; every
    component here occurs literally. Returns the new fvars and goal. -/
def synGeneralize (g : MVarId) (es : Array Lean.Expr) : MetaM (Array FVarId × MVarId) :=
  g.withContext do
    let ty ← instantiateMVars (← g.getType)
    let mut m : Std.HashMap Lean.Expr Nat := {}
    for i in [0:es.size] do m := m.insert es[i]! i
    let mut xdecls : Array (Name × (Array Lean.Expr → MetaM Lean.Expr)) := #[]
    for e in es do
      let t ← inferType e
      xdecls := xdecls.push (← mkFreshUserName `v, fun _ => pure t)
    let m' := m
    let newTy ← withLocalDeclsD xdecls fun xs => do
      let body := ty.replace fun x => (m'.get? x).map (xs[·]!)
      let mut hdecls : Array (Name × (Array Lean.Expr → MetaM Lean.Expr)) := #[]
      for i in [0:es.size] do
        hdecls := hdecls.push (← mkFreshUserName `hv, fun _ => mkEq es[i]! xs[i]!)
      withLocalDeclsD hdecls fun hs => mkForallFVars (xs ++ hs) body
    let mv ← mkFreshExprSyntheticOpaqueMVar newTy (← g.getTag)
    let refls ← es.mapM mkEqRefl
    -- `id` keeps `instantiateMVars` from beta-reducing `(fun xs hs => P) es
    -- refls`, which would substitute the components into the WHOLE rest of
    -- the proof once per step (quadratic; minutes on long programs).
    g.assign (mkAppN (mkApp2 (mkConst ``id [Level.zero]) newTy mv) (es ++ refls))
    mv.mvarId!.introNP (2 * es.size)

/-- Rewrite every occurrence of `hits[i]` in the target `ty` of `g` with
    `prfs[i] : hits[i] = vᵢ` at once (see `generalizeState`, step 1). -/
def rewriteHits (g : MVarId) (ty : Lean.Expr) (hits : Array Lean.Expr)
    (idx : Std.HashMap Lean.Expr Nat) (prfs : Array Lean.Expr) : MetaM MVarId :=
  g.withContext do
    let mut decls : Array (Name × (Array Lean.Expr → MetaM Lean.Expr)) := #[]
    let mut names : Array Lean.Expr := #[]
    for i in [0:hits.size] do
      let t ← inferType hits[i]!
      decls := decls.push (`y, fun _ => pure t)
      let some (_, _, v) := (← instantiateMVars (← inferType prfs[i]!)).eq?
        | throwError "rewriteHits: not an equation"
      names := names.push v
    let (f, newTy) ← withLocalDeclsD decls fun ys => do
      let body := ty.replace fun x => (idx.get? x).map (ys[·]!)
      pure (← mkLambdaFVars ys body, body.replaceFVars ys names)
    let mut p ← mkCongrArg f prfs[0]!
    for q in prfs[1:] do p ← mkCongr p q
    g.replaceTargetEq newTy (← mkExpectedTypeHint p (← mkEq ty newTy))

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
  -- 1. Rewrite known components to their names until none is left (a
  --    rewrite can expose an enclosing component that is known too). All
  --    hits of a round are rewritten at once, syntactically: with
  --    `F := fun ys => goal[hits := ys]`, `congr (… (congrArg F h₁) …) hₙ`
  --    proves `F hits = F names`; `MVarId.rewrite` would match each hit
  --    against every same-headed subterm with `isDefEq`.
  let mut changed := true
  while changed do
    changed := false
    let g ← getMainGoal
    let ty ← instantiateMVars (← g.getType)
    let comps ← stateComponents ty
    let mut hits : Array Lean.Expr := #[]
    let mut idx : Std.HashMap Lean.Expr Nat := {}
    for c in comps do
      if idx.contains c then continue
      if cache.contains c then
        idx := idx.insert c hits.size
        hits := hits.push c
    if hits.isEmpty then break
    let g' ← rewriteHits g ty hits idx (hits.map (cache[·]!))
    replaceMainGoal [g']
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
    let tm0 ← IO.monoMsNow
    -- Minimal components: no other component occurs inside.
    let uset : Std.HashSet Lean.Expr := Std.HashSet.ofArray uniq
    let minimal := uniq.filter fun c =>
      !(c.find? (fun d => d != c && uset.contains d)).isSome
    let pick := if minimal.isEmpty then uniq else minimal
    -- The defining equations `e = x` are kept as hypotheses (without them
    -- the variable forgets what it stands for: sound but useless).
    let tm1 ← IO.monoMsNow
    let (fvars, g') ← synGeneralize g pick
    replaceMainGoal [g']
    let tm2 ← IO.monoMsNow
    for i in [0:pick.size] do
      if pick[i]!.isLambda then
        -- Function components: replace `h : (fun j k => …) = c` by its
        -- pointwise form (a rewrite rule for applications only).
        let hc ← pointwise fvars[pick.size + i]!
        let (lam, prf) ← withMainContext (lamEqOf hc)
        cache := cache.insert lam prf
      else
        cache := cache.insert pick[i]! (mkFVar fvars[pick.size + i]!)
    if (← IO.getEnv "MCF_DEBUG_LOG").isSome && tm2 - tm0 > 500 then
      dbgLog s!"  gen round {rounds}: {uniq.size} comps, {pick.size} picked; minimal {tm1 - tm0}ms generalize {tm2 - tm1}ms rest {(← IO.monoMsNow) - tm2}ms"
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
theorem cond_self_p {α : Type} (c : Bool) (a : α) : (bif c then a else a) = a := by
  cases c <;> rfl
theorem cond_false_p {α : Type} (a b : α) : (bif false then a else b) = b := by rw [Bool.cond_false]

/-- Constant addition, for the same reason with a proof term: core's
    `BitVec.reduceAdd` is a definitional rewrite too, and once it is merged
    with the unfolding of `applyOp` the kernel adds the second constant one
    `succ` at a time (`-1 + -1`: deep recursion; `-7 + 3`: seconds). -/
theorem add_lit_p (x y z : Val) (h : (x + y == z) = true) : x + y = z := eq_of_beq h

simproc_decl addLitP ((_ : BitVec 32) + (_ : BitVec 32)) := fun e => do
  let_expr HAdd.hAdd _ _ _ _ x y ← e | return .continue
  let some ⟨n, a⟩ ← getBitVecValue? x | return .continue
  let some ⟨m, b⟩ ← getBitVecValue? y | return .continue
  unless n = 32 && m = 32 do return .continue
  let z := toExpr (BitVec.ofNat 32 (a.toNat + b.toNat))
  return .done { expr := z, proof? := some (mkApp4 (mkConst ``add_lit_p) x y z (← mkEqRefl (mkConst ``true))) }

/-- A constant factor goes right, whichever side wrote it. -/
theorem mul_lit_p (x y : Val) : x * y = y * x := BitVec.mul_comm x y
simproc_decl mulLitP ((_ : BitVec 32) * (_ : BitVec 32)) := fun e => do
  let_expr HMul.hMul _ _ _ _ x y ← e | return .continue
  if (← getBitVecValue? x).isNone || (← getBitVecValue? y).isSome then return .continue
  return .visit { expr := ← mkMul y x, proof? := some (mkApp2 (mkConst ``mul_lit_p) x y) }

/-! Oracle calls (Mcf/Dead.lean), with proof terms for the same reason. -/
/-- `blend` around a body that has yet to run (`blendR_mk`). -/
def blendR (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) : St := blend n U r j
theorem wrap_app (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) (g : String) (s : St) :
    wrap n nl P O J g s = answer n nl P O g s (J g s) := by rw [wrap]
theorem wrapN_app (n : Nat) (P : Plan) (O : Oracle) (J : Junk) (g : String) (s : St) :
    wrapN n P O J g s = blend n (P.dead g).2 (O g (dull (P.dead g).1 s)) (J g s) := by rw [wrapN]
theorem wrapC_app (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) (h : String) (s : St) :
    wrapC n nl P O J h s = demand (allHold (norm n nl s) (P.con h).pre)
      (blend n (P.dead (P.con h).fn).2 (O (P.con h).fn (dull (P.dead (P.con h).fn).1 s)) (J h s)) := by
  rw [wrapC]
theorem guardO_app (n nl : Nat) (g : String) (pre : Pre) (rank : Nat) (v : Val) (O : Oracle) (g' : String) (s : St) :
    guardO n nl g pre rank v O g' s = ⟨(O g' s).sc, (O g' s).ls, false, [],
      !(g' == g && (allHold (norm n nl s) pre && BitVec.ult (getAt (norm n nl s).sc rank) v)), false⟩ := by
  rw [guardO]
theorem answer_none {n nl : Nat} {P : Plan} {g : String} (h : P.sum g = none) (O s j) :
    answer n nl P O g s j = blend n (P.dead g).2 (O g (dull (P.dead g).1 s)) j := by
  unfold answer; rw [h]
theorem answer_some {n nl : Nat} {P : Plan} {g : String} {σ : Sum} (h : P.sum g = some σ) (O s j) :
    answer n nl P O g s j = blendR n (P.dead g).2 (mix n nl (allHold (norm n nl s) σ.pre)
        (runList noO true σ.code (norm n nl s)) (O g (dull (P.dead g).1 s))) j := by
  unfold answer; rw [h]; rfl
/-- The log of a call that happens iff `p`. (A constant: a call in a call
    gates a gated log, and the lambdas would pile up.) -/
def gate (p : Bool) (o : List (Bool × Ev)) : List (Bool × Ev) := o.map fun e => (p && e.1, e.2)
theorem gate_append (p a b) : gate p (a ++ b) = gate p a ++ gate p b := by rw [gate, List.map_append]; rfl
theorem gate_cons (p a b o) : gate p ((a, b) :: o) = (p && a, b) :: gate p o := by rw [gate]; rfl
theorem gate_nil (p) : gate p [] = [] := by rw [gate]; rfl
theorem gate_gate (p q o) : gate p (gate q o) = gate (p && q) o := by
  simp [gate, Bool.and_assoc]
theorem live_gate_false (o : Log) : live (gate false o) = [] := by
  have := live_map false o; rwa [Bool.cond_false] at this
theorem live_cons_false (e o) : live ((false, e) :: o) = live o := by simp [live]
theorem live_app (a b : Log) : live (a ++ b) = live a ++ live b := live_append a b
theorem live_nil : live [] = [] := rfl
/-- (Only while two are left: `live [e]` must not match, or `simp` loops.) -/
theorem live_cons_split (e f : Bool × Ev) (o : Log) : live (e :: f :: o) = live [e] ++ live (f :: o) := by
  rw [← live_append]; rfl
theorem cut_true (P : Plan) : P.cut true = P := rfl
theorem cut_false (n nl : Nat) (P : Plan) (O : Oracle) (J : Junk) :
    wrap n nl (P.cut false) O J = wrapN n P O J := rfl
theorem unf_zero (n nl E u W) : unf n nl E u 0 W = W := by rw [unf]
theorem unf_hit (n nl E u k W s) :
    unf n nl E u (k + 1) W u s = tidy n (runList (unf n nl E u k W) (!s.halted) (E u) (norm n nl s)) := by
  simp [unf]
theorem unf_miss (n nl E u k W g s) (h : (u == g) = false) : unf n nl E u k W g s = W g s := by
  cases k with
  | zero => rfl
  | succ k => simp only [unf, h, Bool.cond_false]
theorem dull_mk (I : List Nat) (a b c d e f) :
    dull I ⟨a, b, c, d, e, f⟩ = ⟨maskSc c I 0 a, b, c, [], false, false⟩ := by rw [dull]
theorem norm_mk (n nl : Nat) (a b c d e f) :
    norm n nl ⟨a, b, c, d, e, f⟩ = ⟨initSlots (entry (getAt a)) 0 n,
      mkLs (fun r => (getL b r).len) (fun r => (getL b r).has) (fun r => (getL b r).val) 0 nl,
      false, [], false, false⟩ := by rw [norm, mkSt]
theorem tidy_mk (n : Nat) (a b c d e f) :
    tidy n ⟨a, b, c, d, e, f⟩ = ⟨initSlots (getAt a) 0 n, b, false, d, e, false⟩ := by rw [tidy]
theorem view_mk (n : Nat) (U : List Nat) (a b c d e f) :
    view n U ⟨a, b, c, d, e, f⟩ =
      ⟨initSlots (fun k => bif memN U k then 0 else getAt a k) 0 n, b, false, [], false, false⟩ := by
  rw [view]
theorem blendR_mk (n nl : Nat) (U : List Nat) (p : Bool) (a b c d e f) (o : St) (j : Nat → Val) :
    blendR n U (mix n nl p ⟨a, b, c, d, e, f⟩ o) j =
      ⟨initSlots (fun k => bif memN U k then j k else bif p then getAt a k else getAt o.sc k) 0 n,
       mkLs (fun i => bif p then (getL b i).len else (getL o.ls i).len)
         (fun i j k => bif p then (getL b i).has j k else (getL o.ls i).has j k)
         (fun i j k => bif p then (getL b i).val j k else (getL o.ls i).val j k) 0 nl,
       false, gate (!p) o.out, !p && o.bad, false⟩ := by
  simp only [blendR, blend, mix, gate]
  congr 1
  exact initSlots_congr 0 n fun k hk => by rw [getAt_initSlots _ 0 n k (by omega), Nat.zero_add]
/-- `St.sel` is unfolded only around a callee result that has been computed
    (or is an oracle's): it would copy an unfinished `runList` into every
    field. -/
theorem sel_blend (pc : Bool) (n U r j s) : St.sel pc (blend n U r j) s =
    ⟨selSc pc (blend n U r j).sc 0 s.sc, selLs pc (blend n U r j).ls 0 s.ls, s.halted,
     s.out ++ gate (pc && !s.bad) (blend n U r j).out, s.bad || (pc && (blend n U r j).bad), s.fail⟩ := by
  rw [St.sel]; simp [blend, gate]
theorem sel_mk (pc : Bool) (a b c d e f s) : St.sel pc ⟨a, b, c, d, e, f⟩ s =
    ⟨selSc pc a 0 s.sc, selLs pc b 0 s.ls, s.halted,
     s.out ++ gate (pc && !s.bad) d, s.bad || (pc && e), s.fail || (pc && !s.bad && f)⟩ := by rw [St.sel]; rfl
theorem demand_blend (ok : Bool) (n U r j) : demand ok (blend n U r j) =
    ⟨(blend n U r j).sc, (blend n U r j).ls, false, (blend n U r j).out, (blend n U r j).bad, !ok⟩ := by
  rw [demand]; rfl
theorem blend_sc (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) (k : Nat) (h : k < n) :
    getAt (blend n U r j).sc k = bif memN U k then j k else getAt r.sc k := by
  simp only [blend]; rw [getAt_initSlots _ 0 n k h, Nat.zero_add]
theorem blend_ls (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) :
    (blend n U r j).ls = r.ls := by rw [blend]
theorem blend_out (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) :
    (blend n U r j).out = r.out := by rw [blend]
theorem blend_bad (n : Nat) (U : List Nat) (r : St) (j : Nat → Val) :
    (blend n U r j).bad = r.bad := by rw [blend]

/-- The simp set that evaluates one `step` (never unfolds `runList`). -/
syntax "mc_step_simp" : tactic
macro_rules
  | `(tactic| mc_step_simp) => `(tactic|
      simp only [step, opStep, St.get, St.setIf, St.list, St.setList, getAt, setAt, getL, setL,
        applyOp, divLike, lit, evalCond, condsOf, holds, allHold, initHold, lastHold,
        applyStores, bindArgs, fdiv, fmod, cut_true, cut_false, wrap_app, wrapC_app, wrapN_app, guardO_app, mc_dead, dull_mk, maskSc, memN,
        unf_zero, unf_hit, norm_mk, tidy_mk, blendR_mk, sel_blend, sel_mk, demand_blend, gate_append, gate_cons, gate_nil, gate_gate,
        initSlots, mkLs, entry, allHold,
        blend_sc, blend_ls, blend_out, blend_bad, Nat.reduceLT, selSc, selLs, St.haltedTo_mk, St.orHalted_mk, St.keepRet_mk,
        sread, swrite, pathExists, locIdx, locOk, normIdx, nidx, inRange,
        LSt.write, LSt.wfield, LSt.append, LSt.del, LSt.reset, Elt.has, Elt.val,
        lookupF, Lit.toElt, litHas, litVal, List.map_cons, List.map_nil, List.length_cons,
        List.length_nil,
        true_and_p, and_true_p, false_and_p, and_false_p,
        not_false_p, not_true_p, true_or_p, or_true_p,
        false_or_p, or_false_p, cond_true_p, cond_false_p,
        Nat.reduceAdd, Nat.reduceBEq, String.reduceBEq, answer_none, unf_miss, BitVec.reduceOfInt, BitVec.reduceOfNat,
        addLitP, mulLitP, BitVec.reduceSLT, BitVec.reduceSLE, BitVec.reduceBEq, BitVec.add_assoc, BitVec.add_zero,
        beq_self_eq_true,
        List.nil_append, List.append_nil])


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
  ``gate_append, ``gate_cons, ``gate_nil, ``gate_gate, ``live_nil, ``Ev.eff.injEq]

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
          -- (Calls stay named: `oracleCongrDefs` and `splitFlag?` look for them.)
          if rhs.isFVar && isAtomic lhs && !isOracleApp lhs && !lhs.containsFVar rhs.fvarId! then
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

/-- Per hypothesis: the variable it defines (a defining equation `e = v`)
    and the variables it mentions (of `e` for a definition). Types never
    change, so one cache serves every goal of a `mc_finish`. -/
abbrev HypCache := IO.Ref (Std.HashMap FVarId (Option (Option FVarId × Array FVarId)))

def hypInfo (cache : HypCache) (d : LocalDecl) : MetaM (Option (Option FVarId × Array FVarId)) := do
  if let some r := (← cache.get).get? d.fvarId then return r
  let r ← do
    if d.isImplementationDetail || !(← isProp d.type) then pure none
    else
      let t ← instantiateMVars d.type
      let mut defd : Option FVarId := none
      if let some (_, _, rhs) := t.eq? then
        if rhs.isFVar then
          -- (nested: a `←` inside `&&` would run before the test)
          if (← rhs.fvarId!.getUserName).toString.startsWith "v" then
            defd := some rhs.fvarId!
      let src := match defd, t.eq? with
        | some _, some (_, lhs, _) => lhs
        | _, _ => t
      pure (some (defd, (Lean.collectFVars {} src).fvarIds))
  cache.modify (·.insert d.fvarId r)
  return r

/-- Keep only the hypotheses in the goal's cone of influence. A defining
    equation `e = v` (from `generalize`; `v` a variable) is kept iff `v` is
    relevant, and then makes `e`'s variables relevant; any other hypothesis
    is kept iff it mentions a relevant variable (and then makes all of its
    variables relevant). The goal is REBUILT over the relevant variables and
    kept hypotheses only (clearing thousands of hypotheses one by one is
    quadratic). -/
def pruneHypsWith (cache : HypCache) : TacticM Unit := withMainContext do
  let g ← getMainGoal
  let ctx ← getLCtx
  let mut hyps : Array (FVarId × Option FVarId × Array FVarId) := #[]
  for d in ctx do
    if let some (defd, vars) ← hypInfo cache d then
      hyps := hyps.push (d.fvarId, defd, vars)
  -- Worklist over variables: a variable becoming relevant takes its
  -- defining equations and every other hypothesis that mentions it.
  let mut trig : Std.HashMap FVarId (Array Nat) := {}
  for i in [0:hyps.size] do
    let (_, defd, vars) := hyps[i]!
    match defd with
    | some v => trig := trig.insert v ((trig.getD v #[]).push i)
    | none => for x in vars do trig := trig.insert x ((trig.getD x #[]).push i)
  let tgt ← instantiateMVars (← g.getType)
  let mut rel : Std.HashSet FVarId := {}
  let mut work : Array FVarId := #[]
  for x in (Lean.collectFVars {} tgt).fvarIds do
    unless rel.contains x do rel := rel.insert x; work := work.push x
  let mut keep : Std.HashSet FVarId := {}
  -- Facts `b = true/false` (a case split's, `the reference terminates`) are
  -- about the inputs, whatever variables name the conditions: kept, except
  -- that termination only matters to goals about flags.
  let flagGoal := match tgt.eq? with
    | some (ty, _, _) => ty.isConstOf ``Bool
    | none => false
  for i in [0:hyps.size] do
    let (h, defd, vars) := hyps[i]!
    if defd.isSome then continue
    let t ← instantiateMVars (← h.getType)
    let some (_, _, b) := t.eq? | continue
    unless b.isConstOf ``Bool.true || b.isConstOf ``Bool.false do continue
    let mut seen : Std.HashSet FVarId := {}
    let mut todo := vars
    let mut term := (t.find? (·.isConstOf ``St.bad)).isSome
    while !todo.isEmpty do
      let x := todo.back!
      todo := todo.pop
      if seen.contains x then continue
      seen := seen.insert x
      for k in trig.getD x #[] do
        let (h', defd', vars') := hyps[k]!
        if defd' == some x then
          todo := todo ++ vars'
          if ((← h'.getType).find? (·.isConstOf ``St.bad)).isSome then term := true
    if !term || flagGoal then
      keep := keep.insert h
      for y in vars do
        unless rel.contains y do rel := rel.insert y; work := work.push y
  while !work.isEmpty do
    let x := work.back!
    work := work.pop
    for i in trig.getD x #[] do
      let (h, defd, vars) := hyps[i]!
      if keep.contains h then continue
      keep := keep.insert h
      for y in vars do
        unless rel.contains y do rel := rel.insert y; work := work.push y
      if let some v := defd then
        unless rel.contains v do rel := rel.insert v; work := work.push v
  -- Close the kept part over itself: a variable's type, a let value, or a
  -- kept hypothesis may mention further free variables.
  -- Few to drop: clear them. Many: rebuild the goal over what is kept.
  if (hyps.size - keep.size) * 4 < hyps.size then
    let mut drop : Array FVarId := #[]
    for (h, _, _) in hyps do
      unless keep.contains h do drop := drop.push h
    replaceMainGoal [← g.tryClearMany drop]
    return
  let mut sel : Array Lean.Expr := #[]
  let mut need : Std.HashSet FVarId := {}
  for d in ctx do
    if d.isImplementationDetail then continue
    if rel.contains d.fvarId || keep.contains d.fvarId then need := need.insert d.fvarId
  let mut grow := true
  while grow do
    grow := false
    for d in ctx do
      if d.isImplementationDetail || !need.contains d.fvarId then continue
      let mut fs := (Lean.collectFVars {} (← instantiateMVars d.type)).fvarIds
      if let some v := d.value? then fs := fs ++ (Lean.collectFVars {} (← instantiateMVars v)).fvarIds
      for y in fs do
        unless need.contains y do need := need.insert y; grow := true
  for d in ctx do
    if !d.isImplementationDetail && need.contains d.fvarId then sel := sel.push d.toExpr
  let ty ← mkForallFVars sel tgt
  let mv ← withLCtx {} {} (mkFreshExprMVar ty .syntheticOpaque (← g.getTag))
  g.assign (mkAppN (mkApp2 (mkConst ``id [Level.zero]) ty mv) sel)
  let (_, g') ← mv.mvarId!.introNP sel.size
  replaceMainGoal [g']

def pruneHyps : TacticM Unit := do
  pruneHypsWith (← IO.mkRef {})

theorem funext2 {f g : Val → Nat → α} (h : ∀ j k, f j k = g j k) : f = g :=
  funext fun j => funext (h j)

/-- The pointwise equations `∀ j k, c j k = …` in the context. -/
def pointwiseHyps : TacticM (Array FVarId) := withMainContext do
  let mut out := #[]
  for d in ← getLCtx do
    if !d.isImplementationDetail && d.userName.toString.startsWith "hc" then out := out.push d.fvarId
  return out

/-- Merge variables with syntactically equal definitions (`e = v`, `e = w`,
    or the pointwise form): merging two oracle results makes everything
    computed from them alike. -/
def mergeDefs : TacticM Unit := do
  for _ in [0:4096] do
    let g ← getMainGoal
    let next ← g.withContext do
      let mut seen : Std.HashMap Lean.Expr (Lean.Expr × Lean.Expr) := {}
      let mut hit : Option (Lean.Expr × Lean.Expr) := none
      for d in ← getLCtx do
        if hit.isSome || d.isImplementationDetail || !(← isProp d.type) then continue
        let t ← instantiateMVars d.type
        let r ← if d.userName.toString.startsWith "hc" && t.isForall then
            forallTelescope t fun xs eq => do
              let some (_, l, b) := eq.eq? | return none
              unless l.getAppFn.isFVar && l.getAppArgs == xs do return none
              pure (some (← mkLambdaFVars xs b, l.getAppFn, true))
          else match t.eq? with
            | some (_, l, r) =>
                -- (nested: a `←` inside `&&` would run before the tests)
                if r.isFVar && !l.isFVar && !l.containsFVar r.fvarId! then
                  if (← r.fvarId!.getUserName).toString.startsWith "v" then pure (some (l, r, false))
                  else pure none
                else pure none
            | none => pure none
        let some (key, v, isPw) := r | continue
        match seen.get? key with
        | none => seen := seen.insert key (v, d.toExpr)
        | some (w, h) =>
          if v == w then continue
          -- `v = w`, from `e = v` and `e = w`.
          let prf ← if isPw then
              forallTelescope t fun xs _ => do
                let mut p ← mkEqTrans (mkAppN d.toExpr xs) (← mkEqSymm (mkAppN h xs))
                for i in (List.range xs.size).reverse do
                  p ← mkFunExt (← mkLambdaFVars #[xs[i]!] p)
                pure p
            else mkEqTrans (← mkEqSymm d.toExpr) h
          hit := some (← mkEq v w, prf)
      return hit
    let some (ty, prf) := next | return
    let g' ← g.withContext do
      let (h, g1) ← (← g.assert `hmg ty prf).intro1P
      return (← substCore g1 h (symm := false) (tryToSkip := true)).2
    replaceMainGoal [g']

/-- Is the goal an equation of flags? -/
def isBoolEq (g : MVarId) : MetaM Bool := do
  match (← instantiateMVars (← g.getType)).eq? with
  | some (ty, _, _) => return ty.isConstOf ``Bool
  | none => return false

/-- Side proof of `sa = sb` (two explicit callee entry states) in the
    main goal's context: per component, `bv_decide` with `secs`. Leaves the
    goal list as it found it; `none` (state restored) on failure. -/
def proveStEq (sa sb : Lean.Expr) (secs : Nat) (slow : Option (IO.Ref Bool) := none) :
    TacticM (Option Lean.Expr) := do
  let g ← getMainGoal
  let saved ← saveState
  let cur ← IO.mkRef ""
  let r ← g.withContext do
    let mv ← mkFreshExprMVar (← mkEq sa sb)
    try
      setGoals [mv.mvarId!]
      evalTactic (← `(tactic| simp only [St.mk.injEq, List.cons.injEq, LSt.mk.injEq, and_true,
        true_and, and_self]))
      splitGoal
      -- The `halted` flags first: calls on different paths are never equal,
      -- and their flags say so without a hard problem.
      let gs := (← (← getGoals).mapM fun sg => return (sg, ← isBoolEq sg)).toArray
      let gs := (gs.filter (·.2) ++ gs.filter (!·.2)).map (·.1)
      for sg in gs do
        setGoals [sg]
        -- A storage list's contents: equal at every element and field.
        if let some (ty, _, _) := (← instantiateMVars (← sg.getType)).eq? then
          if ty.isArrow then
            let (_, sg') ← (← sg.apply (← mkConstWithFreshMVarLevels ``funext2)).head!.introNP 2
            setGoals [sg']
            simpWith #[``cond_self_p] #[] (← pointwiseHyps) #[]
            if (← getGoals).isEmpty then continue
        pruneHyps
        if (← IO.getEnv "MCF_DEBUG_LOG").isSome then
          cur.set (toString (← ppGoal (← getMainGoal)))
        let t := Syntax.mkNumLit (toString secs)
        evalTactic (← `(tactic| bv_decide (config := { timeout := $t })))
      pure (some (← instantiateMVars mv))
    catch e =>
      if let some r := slow then
        if ((← e.toMessageData.toString).splitOn "timed out").length > 1 then r.set true
      if (← IO.getEnv "MCF_DEBUG_LOG").isSome then
        dbgLog s!"proveStEq failed: {(← e.toMessageData.toString).take 60} on\n{← cur.get}"
      pure none
  match r with
  | some prf => setGoals [g]; return some prf
  | none => restoreState saved; return none

/-- Side proof of `a = b` (two values); `none` (state restored) on failure. -/
def proveValEq (a b : Lean.Expr) (secs : Nat) : TacticM (Option Lean.Expr) := do
  let g ← getMainGoal
  let saved ← saveState
  let r ← g.withContext do
    let mv ← mkFreshExprMVar (← mkEq a b)
    try
      setGoals [mv.mvarId!]
      pruneHyps
      let t := Syntax.mkNumLit (toString secs)
      evalTactic (← `(tactic| bv_decide (config := { timeout := $t })))
      pure (some (← instantiateMVars mv))
    catch _ => pure none
  match r with
  | some prf => setGoals [g]; return some prf
  | none => restoreState saved; return none

/-- Prove `a = b` for two different variables and merge them (then
    everything computed from them alike, `mergeDefs`). -/
def mergeVals (a b : Lean.Expr) (secs : Nat) : TacticM Bool := do
  unless a.isFVar && b.isFVar && a != b do return false
  let some prf ← proveValEq a b secs | return false
  let g ← getMainGoal
  let g' ← g.withContext do
    let (h, g1) ← (← g.assert `hmv (← mkEq a b) prf).intro1P
    return (← substCore g1 h (symm := false) (tryToSkip := true)).2
  replaceMainGoal [g']
  mergeDefs
  return true

/-- The conjuncts `a = b` of the goal. -/
partial def conjEqs (t : Lean.Expr) : List (Lean.Expr × Lean.Expr × Lean.Expr) :=
  if t.isAppOfArity ``And 2 then conjEqs (t.getArg! 0) ++ conjEqs (t.getArg! 1)
  else match t.eq? with
    | some (ty, a, b) => [(ty, a, b)]
    | none => []

/-- With storage and oracle results around, equal values with different
    names hide equal reads of a callee's lists (at the "same" index): merge
    the values the goal equates, one by one. -/
def mergeGoalVals (secs : Nat) : TacticM Unit := do
  let hasLists ← withMainContext do
    let mut st := false
    let mut pw := false
    for d in ← getLCtx do
      if d.isImplementationDetail then continue
      if d.type.isConstOf ``St then st := true
      if d.userName.toString.startsWith "hc" then pw := true
    return st && pw
  unless hasLists do return
  let mut failed := 0
  for _ in [0:512] do
    let eqs ← withMainContext do return conjEqs (← instantiateMVars (← (← getMainGoal).getType))
    let todo := eqs.filter fun (ty, a, b) => !ty.isArrow && a.isFVar && b.isFVar && a != b
    let some (_, a, b) := todo[failed]? | return
    unless ← mergeVals a b secs do failed := failed + 1

/-- Ackermann congruence on NAMED oracle results: for defining equations
    `ha : O g sa = va`, `hb : O g sb = vb` (`generalizeState` names every
    oracle result) with `sa = sb` provable as in `oracleCongr`, substitute
    `vb := va` and drop `hb`. `slow` is set if some pair was undecided in
    time. -/
def oracleCongrDefs (secs : Nat) (slow : IO.Ref Bool) : TacticM Unit := do
  let mut failed : Std.HashSet (FVarId × FVarId) := {}
  -- Pairs whose lists differ in form are tried last, and only until the
  -- failed ones have taken a minute: a program that calls one function many
  -- times has a quadratic number of them, most of them really different, and
  -- each failure is a hard SAT problem.
  let mut spent := 0
  for _ in [0:4096] do
    let g ← getMainGoal
    let defs ← g.withContext do
      let mut out : Array (FVarId × Lean.Expr × Lean.Expr) := #[]
      for d in ← getLCtx do
        if d.isImplementationDetail then continue
        let t ← instantiateMVars d.type
        if let some (_, lhs, rhs) := t.eq? then
          if rhs.isFVar && isOracleApp lhs && (← inferType rhs).isConstOf ``St && !lhs.containsFVar rhs.fvarId! then
            out := out.push (d.fvarId, lhs, rhs)
      return out
    let mut found : Option (FVarId × FVarId × Lean.Expr) := none
    let mut again := false
    for (i, sameLists) in (List.range defs.size).map (·, true) ++ (List.range defs.size).map (·, false) do
      if found.isSome || again then break
      for k in [i+1:defs.size] do
        if !sameLists && spent > 60000 then break
        let (ha, a, _) := defs[i]!
        let (hb, b, _) := defs[k]!
        if failed.contains (ha, hb) then continue
        unless a.getAppFn == b.getAppFn && a.getArg! 0 == b.getArg! 0 do continue
        let sa := a.getArg! 1
        let sb := b.getArg! 1
        if (sa.getArg! 2).isConstOf ``Bool.true || (sb.getArg! 2).isConstOf ``Bool.true then
          if sa != sb then continue
        unless sa.getArg! 3 == sb.getArg! 3 do
          failed := failed.insert (ha, hb); continue
        if (sa.getArg! 1 == sb.getArg! 1) != sameLists then continue
        let t0 ← IO.monoMsNow
        match ← proveStEq sa sb secs slow with
        | some prf => found := some (ha, hb, prf); break
        | none =>
          let mut merged := false
          for (la, lb) in (listElems (sa.getArg! 1)).zip (listElems (sb.getArg! 1)) do
            if la.isAppOfArity ``LSt.mk 3 && lb.isAppOfArity ``LSt.mk 3 then
              if ← mergeVals (la.getArg! 0) (lb.getArg! 0) secs then merged := true; break
          if merged then again := true; break
          failed := failed.insert (ha, hb)
          unless sameLists do spent := spent + ((← IO.monoMsNow) - t0)
    if again then failed := {}; continue
    match found with
    | none => return
    | some (ha, hb, prf) =>
      let g ← getMainGoal
      let g' ← g.withContext do
        let some (_, _, vb) := (← instantiateMVars (← hb.getType)).eq? | throwError "oracleCongrDefs"
        let some (_, a, va) := (← instantiateMVars (← ha.getType)).eq? | throwError "oracleCongrDefs"
        if va == vb then return ← g.clear hb
        -- vb = O g sb = O g sa = va
        let p1 ← mkEqSymm (mkFVar hb)
        let p2 ← mkCongrArg a.appFn! (← mkEqSymm prf)
        let p ← mkEqTrans (← mkEqTrans p1 p2) (mkFVar ha)
        let g1 ← g.assert `hoc (← mkEq vb va) p
        let (h, g2) ← g1.intro1P
        let g3 ← g2.clear hb
        let r ← substCore g3 h (symm := false) (tryToSkip := true)
        pure r.2
      replaceMainGoal [g']
      failed := {}  -- (`substCore` renews the hypotheses)
      mergeDefs

/-- Ackermann for oracle calls (modular checking, `Parse.resolvePair`):
    two calls `O g S₁`, `O g S₂` of the same function on states that differ
    only in their scores and `halted` flag (same lists, same effect log) are
    merged when `S₁ = S₂` is provable: `bv_decide` (timeout `secs`) on the
    component equalities, in each one's cone of influence. The second call is
    then rewritten into the first everywhere (goal and hypotheses), so its
    results become the same atoms. A failed side proof changes nothing. -/
def oracleCongr (secs : Nat) : TacticM Unit := do
  let mut failed : Std.HashSet (Lean.Expr × Lean.Expr) := {}
  for _ in [0:256] do
    let g ← getMainGoal
    let (oracles, apps) ← g.withContext do
      let ctx ← getLCtx
      let mut os : Array FVarId := #[]
      for d in ctx do
        if d.isImplementationDetail then continue
        if ← isDefEq (← instantiateMVars d.type) (mkConst ``Oracle) then os := os.push d.fvarId
      let mut exprs : Array Lean.Expr := #[← instantiateMVars (← g.getType)]
      for d in ctx do
        if !d.isImplementationDetail && (← isProp d.type) then
          exprs := exprs.push (← instantiateMVars d.type)
      let isApp := fun (x : Lean.Expr) =>
        x.getAppNumArgs == 2 && x.getAppFn.isFVar && os.contains x.getAppFn.fvarId! &&
          (x.getArg! 1).isAppOfArity ``St.mk 6 && !x.hasLooseBVars
      let mut apps : Array Lean.Expr := #[]
      for e in exprs do
        for x in ← collectSubterms e isApp do
          unless apps.contains x do apps := apps.push x
      return (os, apps.qsort fun a b => a.approxDepth < b.approxDepth)
    if oracles.isEmpty || apps.size < 2 then return
    let mut found : Option (Lean.Expr × Lean.Expr × Lean.Expr) := none
    for i in [0:apps.size] do
      if found.isSome then break
      for k in [i+1:apps.size] do
        let a := apps[i]!
        let b := apps[k]!
        if failed.contains (a, b) then continue
        unless a.getAppFn == b.getAppFn && a.getArg! 0 == b.getArg! 0 do continue
        let sa := a.getArg! 1
        let sb := b.getArg! 1
        unless sa.getArg! 1 == sb.getArg! 1 && sa.getArg! 3 == sb.getArg! 3 do
          failed := failed.insert (a, b); continue
        -- Side proof of `sa = sb` in the main goal's context.
        let saved ← saveState
        let ok ← g.withContext do
          let mv ← mkFreshExprMVar (← mkEq sa sb)
          try
            setGoals [mv.mvarId!]
            evalTactic (← `(tactic| simp only [St.mk.injEq, List.cons.injEq, and_true, true_and, and_self]))
            splitGoal
            let gs ← getGoals
            for sg in gs do
              setGoals [sg]
              pruneHyps
              let t := Syntax.mkNumLit (toString secs)
              evalTactic (← `(tactic| bv_decide (config := { timeout := $t })))
            pure (some (← instantiateMVars mv))
          catch _ => pure none
        match ok with
        | some prf =>
            -- keep the solved side proof's assignments, restore the goal list
            setGoals [g]
            found := some (a, b, prf)
            break
        | none =>
            restoreState saved
            failed := failed.insert (a, b)
    match found with
    | none => return
    | some (a, b, prf) =>
      -- `O g sb = O g sa`; revert the hypotheses that mention `b`, rewrite, re-intro.
      let g ← getMainGoal
      let g' ← g.withContext do
        let eq ← mkCongrArg a.appFn! (← mkEqSymm prf)
        let mut hs : Array FVarId := #[]
        for d in ← getLCtx do
          if d.isImplementationDetail then continue
          if (← instantiateMVars d.type).find? (· == b) |>.isSome then hs := hs.push d.fvarId
        let (_, g1) ← g.revert hs (preserveOrder := true)
        g1.withContext do
          let r ← g1.rewrite (← instantiateMVars (← g1.getType)) eq
          let g2 ← g1.replaceTargetEq r.eNew r.eqProof
          let (_, g3) ← g2.introNP hs.size
          pure g3
      replaceMainGoal [g']

/-- Drop the defining equations of junk (`J g s = v`): `v` is arbitrary, and
    the equation would keep the whole entry state in its cone. -/
def dropJunk : TacticM Unit := withMainContext do
  let mut hs := #[]
  for d in ← getLCtx do
    if d.isImplementationDetail then continue
    if let some (_, lhs, rhs) := (← instantiateMVars d.type).eq? then
      if rhs.isFVar && isOracleApp lhs && !(← inferType rhs).isConstOf ``St then
        hs := hs.push d.fvarId
  replaceMainGoal [← (← getMainGoal).tryClearMany hs]

/-- The entries of a log that is the literal concatenation of its parts:
    `[e]` or `gate p o`. -/
partial def logParts (e : Lean.Expr) : Array Lean.Expr :=
  if e.isAppOfArity ``HAppend.hAppend 6 then logParts (e.getArg! 4) ++ logParts (e.getArg! 5)
  else if e.isAppOfArity ``List.cons 3 then #[e.getArg! 1] ++ logParts (e.getArg! 2)
  else if e.isAppOf ``List.nil then #[]
  else #[e]

/-- When such an entry happens. -/
def partGuard? (e : Lean.Expr) : Option Lean.Expr :=
  if e.isAppOfArity ``Prod.mk 4 then some (e.getArg! 2)
  else if e.isAppOfArity ``gate 2 then some (e.getArg! 0)
  else none

/-- What it is, apart from that. -/
def partKey (e : Lean.Expr) : Lean.Expr :=
  if e.isAppOfArity ``Prod.mk 4 then
    let x := e.getArg! 3
    if x.isAppOfArity ``Ev.eff 2 then x.getArg! 0 else x
  else if e.isAppOfArity ``gate 2 then e.getArg! 1
  else e

/-- Prove two logs equal piece by piece. -/
partial def splitEffects (g : MVarId) : MetaM (List MVarId) := g.withContext do
  let t ← instantiateMVars (← g.getType)
  let some (ty, a, b) := t.eq? | return [g]
  unless ty.isAppOf ``List || ty.isConstOf ``Log || ty.isAppOf ``Prod || ty.isConstOf ``Ev do return [g]
  if a == b then g.assign (← mkEqRefl a); return []
  if a.isAppOfArity ``live 1 && b.isAppOfArity ``live 1 then
    let h ← mkFreshExprSyntheticOpaqueMVar (← mkEq (a.getArg! 0) (b.getArg! 0))
    g.assign (← mkCongrArg a.appFn! h)
    return ← splitEffects h.mvarId!
  let same := fun (c : Name) (n : Nat) => a.isAppOfArity c n && b.isAppOfArity c n
  if same ``HAppend.hAppend 6 || same ``List.cons 3 || same ``Prod.mk 4 || same ``gate 2 || same ``Ev.eff 2 then
    let n := a.getAppNumArgs
    let h1 ← mkFreshExprSyntheticOpaqueMVar (← mkEq (a.getArg! (n - 2)) (b.getArg! (n - 2)))
    let h2 ← mkFreshExprSyntheticOpaqueMVar (← mkEq (a.getArg! (n - 1)) (b.getArg! (n - 1)))
    g.assign (← mkCongr (← mkCongrArg a.appFn!.appFn! h1) h2)
    return (← splitEffects h1.mvarId!) ++ (← splitEffects h2.mvarId!)
  return [g]

/-- Close `True` or `a = a` (syntactically equal sides; no unfolding). -/
def closeSyntactic (g : MVarId) : MetaM Bool := g.withContext do
  let t ← instantiateMVars (← g.getType)
  if t.isConstOf ``True then g.assign (mkConst ``True.intro); return true
  if let some (_, a, b) := t.eq? then
    if a == b then g.assign (← mkEqRefl a); return true
  return false

/-- A product of two unknowns. -/
def hasProduct (e : Lean.Expr) : Bool :=
  (e.find? fun x => x.isAppOfArity ``HMul.hMul 6 &&
    (x.getArg! 4).hasFVar && (x.getArg! 5).hasFVar).isSome

/-- An atomic condition inside a boolean term. -/
partial def atomOf (c : Lean.Expr) : Option Lean.Expr :=
  if c.isConstOf ``Bool.true || c.isConstOf ``Bool.false then none
  else if c.isAppOfArity ``Bool.not 1 then atomOf (c.getArg! 0)
  else if c.isAppOfArity ``Bool.and 2 || c.isAppOfArity ``Bool.or 2 then
    (atomOf (c.getArg! 0)).orElse fun _ => atomOf (c.getArg! 1)
  else if c.isAppOfArity ``BEq.beq 4 && (c.getArg! 0).isConstOf ``Bool then
    (atomOf (c.getArg! 2)).orElse fun _ => atomOf (c.getArg! 3)
  else some c

/-- Is there one in the context? -/
def contextHasProduct : TacticM Bool := withMainContext do
  (← getLCtx).anyM fun d => return !d.isImplementationDetail && hasProduct (← instantiateMVars d.type)

/-- A condition that the condition `a` is computed from: a named flag is
    traced to its definition, and a test of a value `bif c then … else …` to
    `c`. -/
def baseAtom (a : Lean.Expr) : TacticM Lean.Expr := withMainContext do
  let mut defs : Std.HashMap Lean.Expr Lean.Expr := {}
  for d in ← getLCtx do
    if d.isImplementationDetail then continue
    if let some (_, lhs, rhs) := (← instantiateMVars d.type).eq? then
      if rhs.isFVar && !lhs.isFVar then defs := defs.insert rhs lhs
  let mut cur := a
  for _ in [0:64] do
    let next := if cur.isFVar then (defs.get? cur).bind atomOf
      else if cur.isApp then cur.getAppArgs.findSome? fun x => do
        let l ← defs.get? x
        guard (l.isAppOfArity ``cond 4)
        atomOf (l.getArg! 1)
      else none
    let some n := next | return cur
    cur := n
  return cur

/-- The flag to split on next, if the two sides call a function under
    different conditions (a loop replaced by its formula in some range, or
    unrolled): calls can only be compared where both happen. With `sure`,
    only if some call has no partner with a provably equal flag. With `slow`,
    any call's: on each path the values are easier to compare (no product
    under a condition). -/
def splitFlag? (sure : Bool) (slow : Bool := false) : TacticM (Option Lean.Expr) := do
  let calls ← withMainContext do
    let mut calls : Array (Lean.Expr × Lean.Expr) := #[]
    for d in ← getLCtx do
      if d.isImplementationDetail then continue
      if let some (_, lhs, rhs) := (← instantiateMVars d.type).eq? then
        if rhs.isFVar && isOracleApp lhs && (lhs.getArg! 1).isAppOfArity ``St.mk 6 then
          if (← inferType rhs).isConstOf ``St then
            let h := (lhs.getArg! 1).getArg! 2
            unless h.isConstOf ``Bool.true do calls := calls.push (lhs.appFn!, h)
    return calls
  if (calls.size < 2 && !slow) || calls.size > 12 then return none
  for i in [0:calls.size] do
    let (f, h) := calls[i]!
    let mut other := atomOf h
    let mut alone := true
    for k in [0:calls.size] do
      let (g, h') := calls[k]!
      if i == k || f != g then continue
      if h == h' then
        alone := false
      else
        if other.isNone then other := atomOf h'
        if sure && alone then
          if (← proveValEq h h' 3).isSome then alone := false
    if let (true, some a) := (alone, other) then
      return some (← if slow then baseAtom a else pure a)
  if slow then
    for (_, h) in calls do
      if let some a := atomOf h then return some (← baseAtom a)
  return none

/-- `matches c` (`matches c..c`) says what the value is. -/
theorem pin_p (c x : Val) : (BitVec.sle c x && BitVec.sle x c) = (x == c) := by bv_decide


theorem beq_true_p (b : Bool) : (b == true) = b := by cases b <;> rfl
theorem beq_false_p (b : Bool) : (b == false) = !b := by cases b <;> rfl

/-- After a split: the conditions that hold on this path decide the `bif`s
    on them, so what the two sides computed here looks alike again. -/
def propagateOnce : TacticM Unit := do
  let isFact := fun (t : Lean.Expr) => match t.eq? with
    | some (_, _, b) => b.isConstOf ``Bool.true || b.isConstOf ``Bool.false
    | none => false
  let props : TacticM (Array FVarId × Array FVarId) := withMainContext do
    let mut fs := #[]
    let mut os := #[]
    for d in ← getLCtx do
      if d.isImplementationDetail || !(← isProp d.type) then continue
      if d.userName.toString.startsWith "hc" then continue
      let t ← instantiateMVars d.type
      if isFact t then fs := fs.push d.fvarId
      else if t.eq?.isSome then os := os.push d.fvarId
    return (fs, os)
  let bools := #[``beq_true_p, ``beq_false_p, ``Bool.not_not, ``true_and_p, ``and_true_p, ``false_and_p,
    ``and_false_p, ``not_true_p, ``not_false_p, ``cond_true_p, ``cond_false_p, ``cond_self_p, ``pin_p, ``beq_self_eq_true,
    ``true_or_p, ``or_true_p, ``false_or_p, ``or_false_p]
  let procs := #[``mulLitP, ``BitVec.reduceSLE, ``BitVec.reduceSLT, ``BitVec.reduceBEq, ``BitVec.reduceOfNat, ``BitVec.reduceOfInt]
  let (fs, os) ← props
  simpWith (bools ++ #[``Bool.not_eq_true', ``Bool.not_eq_false', ``Bool.and_eq_true]) procs #[] fs
  if (← getGoals).isEmpty then return
  simpWith bools procs #[] os
  if (← getGoals).isEmpty then return
  -- `a = true ∧ b = true` → two facts.
  for _ in [0:64] do
    let g ← getMainGoal
    let some h ← withMainContext do
        for d in ← getLCtx do
          if !d.isImplementationDetail && (← instantiateMVars d.type).isAppOfArity ``And 2 then return some d.fvarId
        return none
      | break
    let #[c] ← g.cases h | break
    replaceMainGoal [c.mvarId]
  let (fs, os) ← props
  withMainContext <| simpWith bools procs fs os
  if (← getGoals).isEmpty then return
  substTrivial
  mergeDefs

/-- … until that tells nothing new (a decided condition fixes a value,
    which decides the next one). -/
def propagate : TacticM Unit := do
  for _ in [0:40] do
    if (← getGoals).isEmpty then return
    let before : UInt64 ← withMainContext do (← getLCtx).foldlM (fun n d => return mixHash n (← instantiateMVars d.type).hash) (7 : UInt64)
    propagateOnce
    if (← getGoals).isEmpty then return
    let after : UInt64 ← withMainContext do (← getLCtx).foldlM (fun n d => return mixHash n (← instantiateMVars d.type).hash) (7 : UInt64)
    if after == before then return

/-- Merge calls, splitting on such flags (at most `n` deep). -/
partial def mergeCalls (n : Nat) : TacticM Unit := do
  let hard ← contextHasProduct
  let first ← if n == 0 then pure none
    else if hard then splitFlag? false true else splitFlag? true
  let slow ← IO.mkRef false
  if first.isNone then
    oracleCongrDefs 10 slow
    oracleCongr 10
    mergeGoalVals 10
  if n == 0 then return
  let some c ← (if first.isSome then pure first else do splitFlag? false ((← slow.get) || hard)) | return
  if (← IO.getEnv "MCF_DEBUG_LOG").isSome then
    dbgLog s!"finish: case split on {← withMainContext (ppExpr c)}, defined by {← withMainContext do
      let mut out := #[]
      for d in ← getLCtx do
        if let some (_, l, r) := (← instantiateMVars d.type).eq? then
          if r == c || (r.isFVar && c.containsFVar r.fvarId!) then out := out.push f!"{← ppExpr l} = {← ppExpr r}"
      return out}"
  let gs ← withMainContext do
    if c.isFVar then return ((← (← getMainGoal).cases c.fvarId!).map (·.mvarId)).toList
    let stx ← Term.exprToSyntax c
    evalTactic (← `(tactic| cases hq : $stx))
    getGoals
  let mut out := #[]
  for g in gs do
    -- A combination of paths that cannot happen?
    setGoals [g]
    let saved ← saveState
    let dead ← try
        setGoals [← g.exfalso]
        pruneHyps
        evalTactic (← `(tactic| bv_decide (config := { timeout := 3 })))
        pure true
      catch _ => restoreState saved; pure false
    if dead then continue
    setGoals [g]
    let saved ← saveState
    try propagate catch e => dbgLog s!"propagate: {(← e.toMessageData.toString).take 200}"; restoreState saved; setGoals [g]
    if (← getGoals).isEmpty then continue
    mergeCalls (n - 1)
    out := out ++ (← getGoals)
  setGoals out.toList

/-- For a goal `live a = live b` whose parts do not correspond (one side
    calls or acts at more places): drop the parts that cannot happen here. -/
def dropIdle (g : MVarId) : TacticM Unit := do
  setGoals [g]
  let ty ← instantiateMVars (← g.getType)
  let some (_, a, b) := ty.eq? | return
  unless a.isAppOfArity ``live 1 && b.isAppOfArity ``live 1 do return
  let ps := logParts (a.getArg! 0)
  let qs := logParts (b.getArg! 0)
  if ps.map partKey == qs.map partKey then return
  let mut hs := #[]
  for p in (ps ++ qs).filterMap partGuard? do
    if p.isConstOf ``Bool.false || p.isConstOf ``Bool.true then continue
    if let some prf ← withMainContext (proveValEq p (mkConst ``Bool.false) 5) then
      let g ← getMainGoal
      let (h, g') ← (← g.assert `hidle (← g.withContext (mkEq p (mkConst ``Bool.false))) prf).intro1P
      replaceMainGoal [g']
      hs := hs.push h
  withMainContext <| simpWith #[``live_app, ``live_gate_false, ``live_cons_false, ``live_nil, ``List.nil_append,
    ``List.append_nil, ``List.append_assoc, ``live_cons_split] #[] hs #[]

/-- `mc_finish` for one goal, once its calls are merged. -/
def finishRest : TacticM Unit := do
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
        -- By congruence, not by rewriting `x1`: `x2` may contain it (`j + 1`
        -- and `j + 1 + 1`, after two removals).
        let mv ← withLocalDeclD `h (← mkEq x1 x2) fun h => do
          let f ← withLocalDeclD `x (← inferType x1) fun x =>
            mkLambdaFVars #[x] (mkApp3 (mkFVar h1) r1 x f1)
          mkLambdaFVars #[h] (← mkExpectedTypeHint (← mkCongrArg f h) (← mkEq reads[i]! reads[k]!))
        goal ← goal.assert (Name.mkSimple s!"hack{n}") ty (← instantiateMVars mv)
        n := n + 1
    -- The same for the lists a callee left: `(getL v.ls r).has x f`.
    let mut crs : Array (Lean.Expr × Lean.Expr × Lean.Expr × Lean.Expr) := #[]
    for e in exprs do
      for x in ← collectSubterms e (fun x => (x.isAppOfArity ``LSt.has 3 || x.isAppOfArity ``LSt.val 3)
          && !x.hasLooseBVars) do
        let r := (x.appFn!.appFn!, x.getArg! 2, x.getArg! 1, x)
        unless crs.contains r do crs := crs.push r
    let mut extra := 0
    for i in [0:crs.size] do
      for k in [i+1:crs.size] do
        let (h1, f1, x1, r1) := crs[i]!
        let (h2, f2, x2, r2) := crs[k]!
        unless h1 == h2 && f1 == f2 && x1 != x2 && extra < 300 do continue
        extra := extra + 1
        let mv ← withLocalDeclD `h (← mkEq x1 x2) fun h => do
          mkLambdaFVars #[h] (← mkCongrFun (← mkCongrArg h1 h) f1)
        goal ← goal.assert (Name.mkSimple s!"hack{n}") (← mkArrow (← mkEq x1 x2) (← mkEq r1 r2)) mv
        n := n + 1
    let (_, g') ← goal.introNP n
    replaceMainGoal [g']
  -- 3. Substitute away trivial definitions (`x = v`, `5#32 = v`, `sc 3 = v`):
  --    they only cost hypotheses.
  dbgLog "finish: ackermann done"
  substTrivial
  dbgLog "finish: substTrivial done"
  -- 4. Split the goal into its conjuncts (premises of an implication are
  --    introduced first) and give each its own cone of influence: one big
  --    `bv_decide` problem is reflected as ONE closed term, which Lean fails
  --    to compile past a few thousand hypotheses.
  splitGoal
  dbgLog "finish: split"
  let gs := (← (← getGoals).mapM fun g => do dropIdle g; return ← (← getGoals).mapM (splitEffects ·)).flatten.flatten
  let mut out := #[]
  let hc : HypCache ← IO.mkRef {}
  dbgLog s!"finish: {gs.length} goals"
  for g in gs do
    setGoals [g]
    -- Trivial conjuncts (`True`, `x = x`, `(bif c then a else a) = a`)
    -- close before the cone of influence is computed.
    if ← closeSyntactic g then continue
    -- A list's contents (`BodyRel` compares whole states).
    if let some (ty, _, _) := (← instantiateMVars (← g.getType)).eq? then
      if ty.isArrow then
        let (_, g') ← (← g.apply (← mkConstWithFreshMVarLevels ``funext2)).head!.introNP 2
        setGoals [g']
        simpWith #[``cond_self_p, ``true_and_p, ``and_true_p] #[] (← pointwiseHyps) #[]
        if (← getGoals).isEmpty then continue
    try
      evalTactic (← `(tactic| (simp only [cond_self_p, true_and_p, and_true_p]; done)))
      continue
    catch _ => pure ()
    pruneHypsWith hc
    out := out ++ (← getGoals)
  setGoals out.toList
  dbgLog s!"finish: split into {out.size} goals"

/-- Finish: unfold list reads, simplify the residual goal, add Ackermann
    facts for the initial-storage reads. Leaves a goal for `bv_decide`. -/
elab "mc_finish" : tactic => do
  dropJunk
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
  dbgLog "finish: reads unfolded"
  -- 1b. Merge oracle calls on provably equal states (named results first).
  mergeCalls (if ← contextHasProduct then 10 else 6)
  dbgLog "finish: oracleCongr done"
  let mut out := #[]
  for g in ← getGoals do
    setGoals [g]
    finishRest
    out := out ++ (← getGoals)
  setGoals out.toList

end Mcf
