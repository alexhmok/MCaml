import Mcf.SymExec

/-! Closing the last goals. `bv_decide` (SAT) decides bit-vector goals, but
not in useful time when two unknowns are multiplied: the step of a closed
form like `total + p + (n - 1) * p = total + n * p`. Such a goal is split on
the conditions in it; then each branch is an equation (`grind`'s ring
solver) or impossible (`bv_decide`). -/
namespace Mcf
open Lean Meta Elab Tactic

/-- Use the entry condition: values it fixes become literals. -/
macro "mc_pin " h:ident : tactic => `(tactic|
  (try simp only [pin_p, beq_true_p, beq_false_p, Bool.and_eq_true, beq_iff_eq] at $h:ident
   try simp only [$h:ident]))

/-- The innermost undecided condition of a `bif` in `e`. -/
partial def nextSplit (e : Lean.Expr) : Option Lean.Expr := Id.run do
  let isCond := fun (x : Lean.Expr) => x.isAppOfArity ``cond 4 && !x.hasLooseBVars
  let mut cur := e
  let mut best : Option Lean.Expr := none
  for _ in [0:200] do
    let some x := cur.find? isCond | return best
    let c := x.getArg! 1
    match atomOf c with
    | some a => best := some a; cur := a
    | none => return best
  return best

macro "mc_reduce" : tactic => `(tactic|
  simp only [true_and_p, and_true_p, false_and_p, and_false_p, not_false_p, not_true_p, true_or_p,
    or_true_p, false_or_p, or_false_p, cond_true_p, cond_false_p, beq_true_p, beq_false_p,
    Bool.not_not, BitVec.reduceSLT, BitVec.reduceSLE, BitVec.reduceBEq, BitVec.reduceOfNat,
    BitVec.reduceOfInt, BitVec.ofNat_eq_ofNat, Bool.not_false, Bool.not_true] at *)

partial def algebraGo (secs : TSyntax `num) (fuel : Nat) : TacticM Unit := do
  try evalTactic (← `(tactic| mc_reduce)) catch _ => pure ()
  if (← getGoals).isEmpty then return
  let t ← instantiateMVars (← (← getMainGoal).getType)
  let split := nextSplit t
  match fuel, split with
  | fuel + 1, some a =>
    -- A branch the inputs rule out ends here.
    let stx ← withMainContext (Term.exprToSyntax a)
    evalTactic (← `(tactic| cases hq : $stx))
    let gs ← getGoals
    let mut out := #[]
    for g in gs do
      setGoals [g]
      algebraGo secs fuel
      out := out ++ (← getGoals)
    setGoals out.toList
  | _, _ =>
    -- The equation alone: the ring solver should not look at the rest.
    let saved ← saveState
    try
      let g ← getMainGoal
      let hs ← g.withContext do
        return (← (← getLCtx).getFVarIds.filterM fun h => do isProp (← h.getType))
      replaceMainGoal [← g.tryClearMany hs]
      evalTactic (← `(tactic| first | rfl | grind -splitIte -splitMatch))
    catch _ =>
      restoreState saved
      if (← IO.getEnv "MCF_DEBUG_LOG").isSome then logInfo m!"algebra leaf {← getMainGoal}"
      evalTactic (← `(tactic| bv_decide (config := { timeout := $secs })))

elab "mc_algebra " t:num : tactic => do
  unless hasProduct (← instantiateMVars (← (← getMainGoal).getType)) ||
      (← withMainContext do
        (← getLCtx).anyM fun d => return !d.isImplementationDetail && hasProduct (← instantiateMVars d.type)) do
    throwError "mc_algebra: no product of unknowns"
  substDefs fun _ _ => pure true
  if (← instantiateMVars (← (← getMainGoal).getType)).sizeWithoutSharing > 20000 then
    throwError "mc_algebra: too large"
  algebraGo t 14

/-- SAT first, briefly: two runs of the same code are equal gate by gate,
    products included. -/
macro "mc_decide " t:num : tactic =>
  `(tactic| first
    | bv_decide (config := { timeout := 4 })
    | mc_algebra $t
    | bv_decide (config := { timeout := $t }))

end Mcf
