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

  Command semantics follow the decompiled 26.3 server (see verify/README.md,
  "Validation against the decompiled server"). Not modelled: UNSET scores
  (stage-1 precondition: every slot is set on entry).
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

/-- Floor division: `Mth.floorDiv` = `Math.floorDiv` (decompiled 26.3
    `OperationArgument`; also measured in-game 2026-07-07). `MIN / -1` wraps to
    `MIN` (sdiv already does). The zero-divisor case never reaches here: `/=`
    by zero THROWS (`arguments.operation.div0`), see `step`. -/
def fdiv (a b : Val) : Val :=
  let q := a.sdiv b
  let r := a.srem b
  bif (r != 0) && (r.msb != b.msb) then q - 1 else q

/-- Floor modulo: `Mth.positiveModulo` = `Math.floorMod` (decompiled 26.3);
    takes the divisor's sign, exactly SMT-LIB `bvsmod`. Zero divisor: see
    `fdiv`. -/
def fmod (a b : Val) : Val := a.smod b

/-- `/=` and `%=` throw on a zero divisor. -/
@[simp] def divLike : Op → Bool
  | .div | .mod => true
  | _ => false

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

/-- The `if`/`unless` subcommands of an `execute`, in order. -/
@[simp] def condsOf : List Sub → List (Bool × Cond)
  | [] => []
  | .cond p c :: rest => (p, c) :: condsOf rest
  | _ :: rest => condsOf rest

@[simp] def holds (s : St) (pc : Bool × Cond) : Bool := evalCond s pc.2 == pc.1

/-- All conditions hold. -/
@[simp] def allHold (s : St) : List (Bool × Cond) → Bool
  | [] => true
  | x :: rest => holds s x && allHold s rest

/-- All but the last condition hold. -/
@[simp] def initHold (s : St) : List (Bool × Cond) → Bool
  | [] => true
  | x :: rest => match rest with
    | [] => true
    | _ :: _ => holds s x && initHold s rest

/-- The last condition holds (vacuously true if there is none). -/
@[simp] def lastHold (s : St) : List (Bool × Cond) → Bool
  | [] => true
  | x :: rest => match rest with
    | [] => holds s x
    | _ :: _ => lastHold s rest

/-- Apply every `store` subcommand, when `fire`, with the result/success the
    command's callback receives (`ExecuteCommand.storeValue`: `result` or
    `success ? 1 : 0`). -/
@[simp] def applyStores (fire : Bool) (r : Val) (ok : Bool) : List Sub → St → St
  | [], s => s
  | .storeResult k :: rest, s => applyStores fire r ok rest (s.setIf fire k r)
  | .storeSuccess k :: rest, s =>
      applyStores fire r ok rest (s.setIf fire k (bif ok then 1 else 0))
  | _ :: rest, s => applyStores fire r ok rest s

/-- Outcome of one command: new state, the result and success its callback
    receives, and whether it was reached at all (`fired`). An `execute` whose
    intermediate condition fails runs nothing and fires no callback, so its
    stores are NOT written (decompiled 26.3 `BuildContexts.execute`: the fork
    yields no sources). An executable that ran and threw reports `(false, 0)`
    (Brigadier `ContextChain.runExecutable`). -/
structure Outcome where
  st : St
  res : Val
  ok : Bool
  fired : Bool

mutual
/-- One command under path condition `pc`. -/
@[simp] def step (pc : Bool) : Cmd → St → Outcome
  | .set k v, s => ⟨s.setIf pc k (lit v), lit v, true, true⟩
  | .add k v, s => let r := s.get k + lit v; ⟨s.setIf pc k r, r, true, true⟩
  | .remove k v, s => let r := s.get k - lit v; ⟨s.setIf pc k r, r, true, true⟩
  | .get k, s => ⟨s, s.get k, true, true⟩
  | .op d .swap k, s =>
      let a := s.get d; let b := s.get k
      ⟨(s.setIf pc d b).setIf pc k a, b, true, true⟩
  | .op d o k, s =>
      -- `/=`/`%=` by zero throw before writing: target unchanged, result 0.
      let a := s.get d; let b := s.get k
      let ok := !(divLike o && b == 0)
      let r := applyOp o a b
      ⟨s.setIf (pc && ok) d r, bif ok then r else 0, ok, true⟩
  | .exec subs (some c), s =>
      -- Intermediate conditions gate the command; a gated-off chain fires
      -- nothing. Nested `run execute …` composes as one flattened chain.
      let mid := allHold s (condsOf subs)
      let o := step (pc && mid) c s
      let fired := mid && o.fired
      let r := bif o.ok then o.res else 0
      ⟨applyStores (pc && fired) r o.ok subs o.st, r, o.ok, fired⟩
  | .exec subs none, s =>
      -- Terminal condition: earlier conditions are forks (gate), the last is
      -- the executable (passes with 1, else throws → callback (false, 0)).
      let cs := condsOf subs
      let mid := initHold s cs
      let t := lastHold s cs
      let r : Val := bif t then 1 else 0
      ⟨applyStores (pc && mid) r t subs s, r, t, mid⟩
  | .ret v, s => ⟨{ s with halted := s.halted || pc }, lit v, true, true⟩
  | .retRun c, s =>
      -- `ReturnFromCommandCustomModifier`: once reached, the frame is
      -- discarded BEFORE the inner command runs, so the function returns
      -- whether or not the inner command succeeds.
      let o := step pc c s
      ⟨{ o.st with halted := o.st.halted || pc }, o.res, o.ok, o.fired⟩
  | .call _ body, s =>
      -- A `return` inside the callee ends the callee only.
      let s' := runList pc body { s with halted := false }
      ⟨{ s' with halted := s.halted }, 0, true, true⟩
  | .effect t, s => ⟨{ s with out := s.out ++ [(pc, t)] }, 0, true, true⟩

/-- Run commands in order under `pc`; once halted, later commands run under
    a false path condition (their effects are masked). -/
@[simp] def runList (pc : Bool) : List Cmd → St → St
  | [], s => s
  | c :: cs, s => runList pc cs (step (pc && !s.halted) c s).st
end

/-- Run a function body over `n` slots from a fresh, non-halted state. -/
@[simp] def run (n : Nat) (p : List Cmd) (sc : Nat → Val) : St :=
  runList true p ⟨initSlots sc 0 n, false, []⟩

end Mcf
