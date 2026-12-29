/-
  Abstract syntax for the subset of `.mcfunction` commands that MCaml emits:
  scoreboard + execute + return + function calls (inlined) + NBT storage
  lists + opaque world effects.

  Score holders are interned to `Nat` slot ids by the parser (see
  `Mcf.Parse`), storage lists to `Nat` root ids, compound field names to
  `Nat` field ids (≥ 2; 0 and 1 are reserved, see `Mcf.Sem`), so the
  semantics never compares strings and `simp` decides (in)equality of ids
  with the `Nat` literal simprocs.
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

/-- A list index in an NBT path: a literal (`[3]`, `[-1]`), or the value of
    a slot (a macro argument `[$(idx)]`, substituted at call time: the
    resolver snapshots the argument into a hidden slot when the macro
    function is called). `macro` only exists between parsing and
    resolution; a resolved program never contains it. -/
inductive Idx where
  | lit (v : Int)
  /-- A negative literal `-n` (`n ≥ 1`): element `n` from the end. Kept
      apart from `lit` so the index is `len - n` outright: a negative
      literal under a `bif` made kernel checking of the proofs blow up. -/
  | fromEnd (n : Nat)
  | slot (k : Nat)
  | macro (name : String)
  deriving Repr, DecidableEq, Inhabited

/-- An element path into a storage list: `root[idx]` or `root[idx].field`. -/
structure EPath where
  root : Nat
  idx : Idx
  field : Option Nat
  deriving Repr, DecidableEq, Inhabited

/-- A storage list element literal (`3`, `{}`, `{tag:1,h:0,t:0}`). -/
inductive Lit where
  | int (v : Int)
  | comp (fields : List (Nat × Int))
  deriving Repr, DecidableEq, Inhabited

/-- A condition subcommand (`if`/`unless` is the polarity in `Sub.cond`). -/
inductive Cond where
  /-- `score S vars matches lo..hi` (either bound may be absent). -/
  | matches (s : Nat) (lo hi : Option Int)
  /-- `score A vars <cmp> B vars`. -/
  | cmp (a : Nat) (c : Cmp) (b : Nat)
  /-- `data storage <element path>`: the element (field) exists. -/
  | data (p : EPath)
  /-- `data storage <list>`: true, by the precondition that every list
      exists (nothing in the subset removes one). -/
  | exists (root : Nat)
  deriving Repr, DecidableEq, Inhabited

/-- `execute` subcommands before `run`. -/
inductive Sub where
  /-- `if` (polarity = true) / `unless` (polarity = false). -/
  | cond (polarity : Bool) (c : Cond)
  /-- `store result score S vars` (also `store result storage <scalar> int 1`,
      a storage field modelled as a slot). -/
  | storeResult (s : Nat)
  /-- `store success score S vars`. -/
  | storeSuccess (s : Nat)
  /-- `store result|success storage <element path> int 1`
      (`result` = true). -/
  | storeElem (result : Bool) (p : EPath)
  deriving Repr, DecidableEq, Inhabited

mutual
inductive Cmd where
  | set (s : Nat) (v : Int)
  | add (s : Nat) (v : Int)
  | remove (s : Nat) (v : Int)
  | get (s : Nat)
  | op (d : Nat) (o : Op) (s : Nat)
  /-- `execute <subs> run <cmd>` -/
  | exec (subs : List Sub) (run : Cmd)
  /-- `execute <subs>` ending in a condition (no `run`). -/
  | test (subs : List Sub)
  /-- `return <n>` -/
  | ret (v : Int)
  /-- `return run <cmd>`: the function's result is the command's. -/
  | retRun (c : Cmd)
  /-- `return run [execute …] function …`: the function's result is the
      callee's (the call inside has `tail = true`). -/
  | retCall (c : Cmd)
  /-- `function mcaml:<name> [with storage …]`, with the callee body inlined
      by the resolver (`Mcf.Parse.resolve`). `binds` = (hidden slot, source
      slot) pairs: the macro arguments, copied when the call starts.
      `tail`: under a `return run`, so the callee's result is kept. -/
  | call (name : String) (tail : Bool) (binds : List (Nat × Nat)) (body : Cmds)
  /-- A call to a function on a call-graph cycle (`Mcf.Parse`): not inlined
      but run through the oracle (`Mcf.Sem.step`); its body is verified
      separately (`Mcf.Dead.BodyRel`). `tail`, `binds` as for `call`. -/
  | rcall (name : String) (tail : Bool) (binds : List (Nat × Nat))
  /-- `data get storage <element path> 1` -/
  | sget (p : EPath)
  /-- `data modify storage <list> set value [<lit>, …]` -/
  | sset (root : Nat) (lits : List Lit)
  /-- `data modify storage <list> append value <lit>` -/
  | sappend (root : Nat) (lit : Lit)
  /-- `data remove storage <list>[<idx>]` -/
  | sremove (root : Nat) (idx : Idx)
  /-- An opaque observable effect on the world, identified by its full
      command text plus the scores it reads (`tellraw` score components):
      `say`, `tellraw`, `setblock`, `fill`, `summon`, `kill`, `schedule`. -/
  | effect (text : String) (reads : List Nat)

inductive Cmds where
  | nil
  | cons (c : Cmd) (cs : Cmds)
end

deriving instance Repr for Cmd
deriving instance DecidableEq for Cmd, Cmds

instance : Inhabited Cmd := ⟨.ret 0⟩
instance : Inhabited Cmds := ⟨.nil⟩

namespace Cmds
def ofList : List Cmd → Cmds
  | [] => .nil
  | c :: cs => .cons c (ofList cs)

def toList : Cmds → List Cmd
  | .nil => []
  | .cons c cs => c :: toList cs
end Cmds

end Mcf
