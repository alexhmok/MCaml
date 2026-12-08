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
   `St.mk [v₀, …] h out` state;
3. every non-atomic component (slot value, `halted`, each output's path
   condition) is `generalize`d into a fresh variable with an equation
   hypothesis `vᵢ = e`.
Components therefore stay atomic, each step's simp works on small terms, and
`bv_decide` finally receives the program as a list of small definitions.
All of it is ordinary tactic proof, re-checked by the kernel.
-/
namespace Mcf
open Lean Meta Elab Tactic

theorem runList_cons (pc : Bool) (c : Cmd) (cs : List Cmd) (s : St) :
    runList pc (c :: cs) s = runList pc cs (step (pc && !s.halted) c s).st := by
  simp [runList]

theorem runList_nil (pc : Bool) (s : St) : runList pc [] s = s := by
  simp [runList]

/-- Terms that are already atomic and are left alone. -/
def isAtomic (e : Lean.Expr) : Bool :=
  e.isFVar || e.isConstOf ``Bool.true || e.isConstOf ``Bool.false ||
  e.isAppOf ``OfNat.ofNat || e.isAppOf ``BitVec.ofNat ||
  (e.isApp && e.getAppFn.isFVar)      -- `sc i`

partial def listElems (e : Lean.Expr) : List Lean.Expr :=
  if e.isAppOfArity ``List.cons 3 then e.getArg! 1 :: listElems (e.getArg! 2) else []

/-- Non-atomic components of every explicit `St.mk` in `e`. -/
def stateComponents (e : Lean.Expr) : Array Lean.Expr := Id.run do
  let mut acc : Array Lean.Expr := #[]
  for s in (collectSubterms e (·.isAppOfArity ``St.mk 3)) do
    for v in listElems (s.getArg! 0) do
      acc := acc.push v
    acc := acc.push (s.getArg! 1)
    for o in listElems (s.getArg! 2) do
      if o.isAppOfArity ``Prod.mk 4 then acc := acc.push (o.getArg! 2)
  return acc.filter (fun x => !isAtomic x && !x.hasLooseBVars)
where
  /-- All subterms satisfying `p` (pre-order; not descending into matches). -/
  collectSubterms (e : Lean.Expr) (p : Lean.Expr → Bool) : Array Lean.Expr := Id.run do
    let mut out := #[]
    let mut todo := [e]
    for _ in [0:10000000] do
      match todo with
      | [] => break
      | x :: rest =>
        todo := rest
        if p x then
          out := out.push x
        else
          match x with
          | .app f a => todo := f :: a :: todo
          | .lam _ t b _ | .forallE _ t b _ => todo := t :: b :: todo
          | .letE _ t v b _ => todo := t :: v :: b :: todo
          | .mdata _ b | .proj _ _ b => todo := b :: todo
          | _ => pure ()
    return out

/-- Generalize all non-atomic state components in the main goal. -/
def generalizeState : TacticM Unit := do
  let g ← getMainGoal
  let ty ← instantiateMVars (← g.getType)
  let comps := stateComponents ty
  -- dedupe structurally
  let mut uniq : Array Lean.Expr := #[]
  for c in comps do
    unless uniq.contains c do uniq := uniq.push c
  if uniq.isEmpty then return
  -- `hName?` keeps the defining equation `e = x` as a hypothesis; without it
  -- `generalize` forgets what `x` stands for (sound but useless).
  let mut args : Array GeneralizeArg := #[]
  for e in uniq do
    args := args.push { expr := e, xName? := some (← mkFreshUserName `v),
                        hName? := some (← mkFreshUserName `hv) }
  let (_, g') ← g.generalize args
  -- `generalize` leaves `x = e`-style hypotheses as ∀-binders; introduce them.
  let (_, g'') ← g'.intros
  replaceMainGoal [g'']

/-- The simp set that evaluates one `step` (never unfolds `runList`). -/
syntax "mc_step_simp" : tactic
macro_rules
  | `(tactic| mc_step_simp) => `(tactic|
      simp only [step, St.get, St.setIf, getAt, setAt, applyOp, divLike, lit, evalCond, condsOf, holds, allHold, initHold, lastHold,
        applyStores, fdiv, fmod,
        Bool.true_and, Bool.and_true, Bool.false_and, Bool.and_false,
        Bool.not_false, Bool.not_true, Bool.true_or, Bool.or_true,
        Bool.false_or, Bool.or_false, Bool.cond_true, Bool.cond_false,
        Nat.reduceAdd, BitVec.reduceOfInt,
        List.cons_append, List.nil_append])

elab "mc_symexec" : tactic => do
  let mut fuel := 100000
  while fuel > 0 do
    fuel := fuel - 1
    let progressed ← (do evalTactic (← `(tactic| rw [runList_cons])); pure true)
      <|> (do evalTactic (← `(tactic| rw [runList_nil])); pure true)
      <|> pure false
    if !progressed then return
    try evalTactic (← `(tactic| mc_step_simp)) catch _ => pure ()
    generalizeState
  throwError "mc_symexec: out of fuel"

end Mcf
