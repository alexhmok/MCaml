/-
  Abstract syntax for the subset of `.mcfunction` commands that MCaml emits
  (stage 1: scoreboard + execute + return + non-recursive function calls).

  Score holders are interned to `Nat` slot ids by the parser (see
  `Mcf.Parse`), so the semantics never compares strings and `simp` can
  decide slot (in)equality with the `Nat` literal simprocs.
-/
namespace Mcf

/-- `scoreboard players operation D vars <op> S vars`. -/
inductive Op where
  | assign | add | sub | mul | div | mod | min | max | swap
  deriving Repr, DecidableEq, Inhabited

/-- Comparison in `execute if score A vars <cmp> B vars`. -/
inductive Cmp where
  | eq | lt | le | gt | ge
  deriving Repr, DecidableEq, Inhabited

/-- A condition subcommand (`if`/`unless` is the polarity in `Sub.cond`). -/
inductive Cond where
  /-- `score S vars matches lo..hi` (either bound may be absent). -/
  | matches (s : Nat) (lo hi : Option Int)
  /-- `score A vars <cmp> B vars`. -/
  | cmp (a : Nat) (c : Cmp) (b : Nat)
  deriving Repr, DecidableEq, Inhabited

/-- `execute` subcommands before `run`. -/
inductive Sub where
  /-- `if` (polarity = true) / `unless` (polarity = false). -/
  | cond (polarity : Bool) (c : Cond)
  /-- `store result score S vars`. -/
  | storeResult (s : Nat)
  /-- `store success score S vars`. -/
  | storeSuccess (s : Nat)
  deriving Repr, DecidableEq, Inhabited

inductive Cmd where
  | set (s : Nat) (v : Int)
  | add (s : Nat) (v : Int)
  | remove (s : Nat) (v : Int)
  | get (s : Nat)
  | op (d : Nat) (o : Op) (s : Nat)
  | exec (subs : List Sub) (run : Option Cmd)
  /-- `return <n>` -/
  | ret (v : Int)
  /-- `return run <cmd>` -/
  | retRun (c : Cmd)
  /-- `function mcaml:<name>`, with the callee body inlined by the
      resolver (`Mcf.Parse.resolve`). Recursion is rejected there. -/
  | call (name : String) (body : List Cmd)
  /-- An opaque observable effect, identified by its full command text:
      `say …` and literal storage writes (`data modify storage … set value
      <literal>`, `… append value <literal>`, `data remove storage …`).
      Storage READS are unsupported in stage 1, so storage contents can only
      be observed through this ordered effect log, which must match exactly. -/
  | effect (text : String)
  deriving Repr, Inhabited

/-! `DecidableEq` for the nested `Cmd` (not derivable automatically); used by
`native_decide` to check that parsing the file texts yields exactly the AST
the equivalence theorem is about. -/
mutual
def Cmd.decEq : (a b : Cmd) → Decidable (a = b)
  | .set s v, .set s' v' =>
      if h : s = s' ∧ v = v' then isTrue (by obtain ⟨rfl, rfl⟩ := h; rfl)
      else isFalse (by intro e; cases e; exact h ⟨rfl, rfl⟩)
  | .add s v, .add s' v' =>
      if h : s = s' ∧ v = v' then isTrue (by obtain ⟨rfl, rfl⟩ := h; rfl)
      else isFalse (by intro e; cases e; exact h ⟨rfl, rfl⟩)
  | .remove s v, .remove s' v' =>
      if h : s = s' ∧ v = v' then isTrue (by obtain ⟨rfl, rfl⟩ := h; rfl)
      else isFalse (by intro e; cases e; exact h ⟨rfl, rfl⟩)
  | .get s, .get s' =>
      if h : s = s' then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .op d o s, .op d' o' s' =>
      if h : d = d' ∧ o = o' ∧ s = s' then isTrue (by obtain ⟨rfl, rfl, rfl⟩ := h; rfl)
      else isFalse (by intro e; cases e; exact h ⟨rfl, rfl, rfl⟩)
  | .exec subs none, .exec subs' none =>
      if h : subs = subs' then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .exec subs (some c), .exec subs' (some c') =>
      match Cmd.decEq c c' with
      | isTrue hc =>
          if h : subs = subs' then isTrue (by rw [h, hc])
          else isFalse (by intro e; cases e; exact h rfl)
      | isFalse hc => isFalse (by intro e; cases e; exact hc rfl)
  | .exec _ none, .exec _ (some _) => isFalse (by intro e; cases e)
  | .exec _ (some _), .exec _ none => isFalse (by intro e; cases e)
  | .ret v, .ret v' =>
      if h : v = v' then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .retRun c, .retRun c' =>
      match Cmd.decEq c c' with
      | isTrue hc => isTrue (by rw [hc])
      | isFalse hc => isFalse (by intro e; cases e; exact hc rfl)
  | .call n b, .call n' b' =>
      match Cmd.decEqList b b' with
      | isTrue hb =>
          if h : n = n' then isTrue (by rw [h, hb])
          else isFalse (by intro e; cases e; exact h rfl)
      | isFalse hb => isFalse (by intro e; cases e; exact hb rfl)
  | .effect t, .effect t' =>
      if h : t = t' then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .set .., .add .. | .set .., .remove .. | .set .., .get .. | .set .., .op ..
  | .set .., .exec .. | .set .., .ret .. | .set .., .retRun .. | .set .., .call ..
  | .set .., .effect .. | .add .., .set .. | .add .., .remove .. | .add .., .get ..
  | .add .., .op .. | .add .., .exec .. | .add .., .ret .. | .add .., .retRun ..
  | .add .., .call .. | .add .., .effect .. | .remove .., .set .. | .remove .., .add ..
  | .remove .., .get .. | .remove .., .op .. | .remove .., .exec .. | .remove .., .ret ..
  | .remove .., .retRun .. | .remove .., .call .. | .remove .., .effect .. | .get .., .set ..
  | .get .., .add .. | .get .., .remove .. | .get .., .op .. | .get .., .exec ..
  | .get .., .ret .. | .get .., .retRun .. | .get .., .call .. | .get .., .effect ..
  | .op .., .set .. | .op .., .add .. | .op .., .remove .. | .op .., .get ..
  | .op .., .exec .. | .op .., .ret .. | .op .., .retRun .. | .op .., .call ..
  | .op .., .effect .. | .exec .., .set .. | .exec .., .add .. | .exec .., .remove ..
  | .exec .., .get .. | .exec .., .op .. | .exec .., .ret .. | .exec .., .retRun ..
  | .exec .., .call .. | .exec .., .effect .. | .ret .., .set .. | .ret .., .add ..
  | .ret .., .remove .. | .ret .., .get .. | .ret .., .op .. | .ret .., .exec ..
  | .ret .., .retRun .. | .ret .., .call .. | .ret .., .effect .. | .retRun .., .set ..
  | .retRun .., .add .. | .retRun .., .remove .. | .retRun .., .get .. | .retRun .., .op ..
  | .retRun .., .exec .. | .retRun .., .ret .. | .retRun .., .call .. | .retRun .., .effect ..
  | .call .., .set .. | .call .., .add .. | .call .., .remove .. | .call .., .get ..
  | .call .., .op .. | .call .., .exec .. | .call .., .ret .. | .call .., .retRun ..
  | .call .., .effect .. | .effect .., .set .. | .effect .., .add .. | .effect .., .remove ..
  | .effect .., .get .. | .effect .., .op .. | .effect .., .exec .. | .effect .., .ret ..
  | .effect .., .retRun .. | .effect .., .call .. =>
      isFalse (by intro e; cases e)

def Cmd.decEqList : (a b : List Cmd) → Decidable (a = b)
  | [], [] => isTrue rfl
  | [], _ :: _ => isFalse (by intro e; cases e)
  | _ :: _, [] => isFalse (by intro e; cases e)
  | x :: xs, y :: ys =>
      match Cmd.decEq x y, Cmd.decEqList xs ys with
      | isTrue h1, isTrue h2 => isTrue (by rw [h1, h2])
      | isFalse h1, _ => isFalse (by intro e; cases e; exact h1 rfl)
      | _, isFalse h2 => isFalse (by intro e; cases e; exact h2 rfl)
end

instance : DecidableEq Cmd := Cmd.decEq

end Mcf
