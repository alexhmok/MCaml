import Mcf.Syntax

/-
  Semantics of the stage-1 subset.

  Values are `BitVec 32` (Java int: two's-complement wraparound). State is a
  total map from slot id to value, a `halted` flag for `return`, and an
  output log.

  Execution threads a symbolic path condition `pc : Bool` ("this command is
  actually running") instead of branching. Every effect is applied under
  `pc`:
  * slot writes become per-slot `bif pc then new else old`, so the state
    term never duplicates and `bv_decide` sees plain bit-vector `ite`s;
  * an effect (`say`, literal storage write) APPENDS `(pc, text)`
    unconditionally, so the log's shape is fixed
    by the program text. Two programs have equal logs iff they emit the same
    texts in the same order under equivalent conditions (stricter than
    "same observable output", hence sound).

  `simp` symbolically executes a concrete program over a symbolic initial
  state: slot ids are `Nat` literals, decided by the built-in simprocs.

  Edge cases marked UNVERIFIED are modeled to agree with `sim/sim.py` and
  must still be pinned in-game (see verify/README.md).
-/
namespace Mcf

abbrev Val := BitVec 32

/-- Read slot `k` (0 past the end; the parser never produces such ids). -/
@[simp] def getAt : List Val → Nat → Val
  | [], _ => 0
  | x :: _, 0 => x
  | _ :: xs, n + 1 => getAt xs n

/-- Write slot `k` if `pc`. -/
@[simp] def setAt (pc : Bool) : List Val → Nat → Val → List Val
  | [], _, _ => []
  | x :: xs, 0, v => (bif pc then v else x) :: xs
  | x :: xs, n + 1, v => x :: setAt pc xs n v

/-- `[sc i, sc (i+1), …]`, `n` entries. -/
@[simp] def initSlots (sc : Nat → Val) (i : Nat) : Nat → List Val
  | 0 => []
  | n + 1 => sc i :: initSlots sc (i + 1) n

/-- Slot values are an explicit fixed-length list (one entry per slot in
    the shared slot table), so a symbolic write rewrites one list cell and
    a read is a direct projection: the symbolic state stays linear in the
    program size. (A `Nat → Val` closure representation made `simp` re-walk
    the whole write history under binders, which blew up exponentially.) -/
structure St where
  sc : List Val
  halted : Bool
  out : List (Bool × String)

namespace St
@[simp] def get (s : St) (k : Nat) : Val := getAt s.sc k
@[simp] def setIf (s : St) (pc : Bool) (k : Nat) (v : Val) : St :=
  { s with sc := setAt pc s.sc k v }
end St

@[simp] def lit (v : Int) : Val := BitVec.ofInt 32 v

/-- Floor division (`Math.floorDiv`, measured in-game 2026-07-07).
    `MIN / -1` wraps to `MIN` (sdiv already does). Division by zero → 0
    is UNVERIFIED (matches sim.py; vanilla may instead fail the command). -/
def fdiv (a b : Val) : Val :=
  bif b == 0 then 0 else
  let q := a.sdiv b
  let r := a.srem b
  bif (r != 0) && (r.msb != b.msb) then q - 1 else q

/-- Floor modulo (`Math.floorMod`): result takes the divisor's sign, which is
    exactly SMT-LIB `bvsmod`. Modulo by zero → 0 is UNVERIFIED (sim.py). -/
def fmod (a b : Val) : Val :=
  bif b == 0 then 0 else a.smod b

@[simp] def applyOp : Op → Val → Val → Val
  | .assign, _, b => b
  | .add, a, b => a + b
  | .sub, a, b => a - b
  | .mul, a, b => a * b
  | .div, a, b => fdiv a b
  | .mod, a, b => fmod a b
  | .min, a, b => bif a.sle b then a else b
  | .max, a, b => bif a.sle b then b else a
  | .swap, _, b => b   -- handled separately in `step`

@[simp] def evalCond (s : St) : Cond → Bool
  | .matches k lo hi =>
      (match lo with | some l => (lit l).sle (s.get k) | none => true) &&
      (match hi with | some h => (s.get k).sle (lit h) | none => true)
  | .cmp a c b =>
      let x := s.get a; let y := s.get b
      match c with
      | .eq => x == y
      | .lt => x.slt y
      | .le => x.sle y
      | .gt => y.slt x
      | .ge => y.sle x

/-- Conjunction of all `if`/`unless` subcommands. -/
@[simp] def condsHold (s : St) : List Sub → Bool
  | [] => true
  | .cond p c :: rest => (evalCond s c == p) && condsHold s rest
  | _ :: rest => condsHold s rest

/-- Apply every `store` subcommand (if `pc`) with the result/success.
    Failed conditions store 0 for both modes: UNVERIFIED (sim.py). -/
@[simp] def applyStores (pc : Bool) (r : Val) (ok : Bool) : List Sub → St → St
  | [], s => s
  | .storeResult k :: rest, s => applyStores pc r ok rest (s.setIf pc k r)
  | .storeSuccess k :: rest, s =>
      applyStores pc r ok rest (s.setIf pc k (bif ok then 1 else 0))
  | _ :: rest, s => applyStores pc r ok rest s

mutual
/-- One command under path condition `pc`: new state, result, success. -/
@[simp] def step (pc : Bool) : Cmd → St → St × Val × Bool
  | .set k v, s => (s.setIf pc k (lit v), lit v, true)
  | .add k v, s => let r := s.get k + lit v; (s.setIf pc k r, r, true)
  | .remove k v, s => let r := s.get k - lit v; (s.setIf pc k r, r, true)
  | .get k, s => (s, s.get k, true)
  | .op d .swap k, s =>
      let a := s.get d; let b := s.get k
      ((s.setIf pc d b).setIf pc k a, b, true)
  | .op d o k, s =>
      let r := applyOp o (s.get d) (s.get k); (s.setIf pc d r, r, true)
  | .exec subs run, s =>
      let ok := condsHold s subs
      let inner : St × Val × Bool := match run with
        | some c => step (pc && ok) c s
        | none => (s, 1, true)   -- terminal `if score …`: result 1
      let r := bif ok then inner.2.1 else 0
      let succ := ok && inner.2.2
      (applyStores pc r succ subs inner.1, r, succ)
  | .ret v, s => ({ s with halted := s.halted || pc }, lit v, true)
  | .retRun c, s =>
      let o := step pc c s
      ({ o.1 with halted := o.1.halted || pc }, o.2.1, o.2.2)
  | .call _ body, s =>
      -- A `return` inside the callee ends the callee only.
      let s' := runList pc body { s with halted := false }
      ({ s' with halted := s.halted }, 0, true)
  | .effect t, s => ({ s with out := s.out ++ [(pc, t)] }, 0, true)

/-- Run commands in order under `pc`; once halted, later commands run under
    a false path condition (their effects are masked). -/
@[simp] def runList (pc : Bool) : List Cmd → St → St
  | [], s => s
  | c :: cs, s => runList pc cs (step (pc && !s.halted) c s).1
end

/-- Run a function body over `n` slots from a fresh, non-halted state. -/
@[simp] def run (n : Nat) (p : List Cmd) (sc : Nat → Val) : St :=
  runList true p ⟨initSlots sc 0 n, false, []⟩

end Mcf
