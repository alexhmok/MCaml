import Mcf.Syntax

/-
  Semantics of the supported subset.

  Values are `BitVec 32` (Java int: two's-complement wraparound). State:
  * `sc`: a total map from slot id to value (a fixed-length list);
  * `ls`: one entry per storage list (root id = index), see `LSt`;
  * `halted`: a `return` ran in the current function;
  * `out`: the effect log.

  Execution threads a symbolic path condition `pc : Bool` ("this command is
  actually running") instead of branching. Every effect is applied under
  `pc`:
  * slot writes become per-slot `bif pc then new else old`, so the state
    term never duplicates and `bv_decide` sees plain bit-vector `ite`s;
  * list writes become `bif pc ∧ … then new else old` inside the list's
    cell functions;
  * an effect APPENDS `(pc && !bad, text, values)` unconditionally, so the log's
    shape is fixed by the program text. Two programs have equal logs iff
    they emit the same texts in the same order under equivalent conditions
    (stricter than "same observable output", hence sound).

  Command semantics follow the decompiled 26.3 server (see verify/README.md,
  "Validation against the decompiled server").

  Preconditions (stated in `Mcf.Equiv`): every slot is SET on entry (unset
  scores are not modelled), every storage list the program touches EXISTS
  and is a list whose elements are ints or compounds with int fields, and
  every scalar storage field (`mcaml:tmp args.idx`, modelled as a slot)
  exists and is an int.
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

/-! ### Storage lists

A list is its length plus, for every index `j` and field id `k`, whether
the field is present (`has j k`) and its value (`val j k`). Field ids:
* `0` — the element itself as an int: present iff the element IS an int;
* `1` — the element's "rest": the fields the program never mentions. Present
  with value `o` iff they are those of the INITIAL element at index `o`;
  absent iff the element was written whole (then it has none);
* `≥ 2` — named compound fields (meaningful only when field 0 is absent).
Only `0 ≤ j < len` is meaningful. -/
structure LSt where
  len : Val
  has : Val → Nat → Bool
  val : Val → Nat → Val

@[simp] def emptyL : LSt := ⟨0, fun _ _ => false, fun _ _ => 0⟩

@[simp] def getL : List LSt → Nat → LSt
  | [], _ => emptyL
  | x :: _, 0 => x
  | _ :: xs, n + 1 => getL xs n

@[simp] def setL : List LSt → Nat → LSt → List LSt
  | [], _, _ => []
  | _ :: xs, 0, v => v :: xs
  | x :: xs, n + 1, v => x :: setL xs n v

/-- A whole element value (a literal, or a stored int). -/
inductive Elt where
  | int (v : Val)
  | comp (fields : List (Nat × Val))

@[simp] def lookupF (k : Nat) : List (Nat × Val) → Bool × Val
  | [] => (false, 0)
  | (k', v) :: rest => bif k' == k then (true, v) else lookupF k rest

@[simp] def Elt.has : Elt → Nat → Bool
  | .int _, k => k == 0
  | .comp fs, k => (lookupF k fs).1

@[simp] def Elt.val : Elt → Nat → Val
  | .int v, k => bif k == 0 then v else 0
  | .comp fs, k => (lookupF k fs).2

@[simp] def lit (v : Int) : Val := BitVec.ofInt 32 v

@[simp] def Lit.toElt : Lit → Elt
  | .int v => .int (lit v)
  | .comp fs => .comp (fs.map fun (k, v) => (k, lit v))

namespace LSt
/-- Replace element `i` whole, if `g`. -/
@[simp] def write (g : Bool) (l : LSt) (i : Val) (e : Elt) : LSt :=
  ⟨l.len, fun j k => bif g && j == i then e.has k else l.has j k,
          fun j k => bif g && j == i then e.val k else l.val j k⟩

/-- Set field `k` of element `i`, if `g`. -/
@[simp] def wfield (g : Bool) (l : LSt) (i : Val) (k : Nat) (v : Val) : LSt :=
  ⟨l.len, fun j k' => bif g && j == i && k' == k then true else l.has j k',
          fun j k' => bif g && j == i && k' == k then v else l.val j k'⟩

/-- Append `e`, if `g`. -/
@[simp] def append (g : Bool) (l : LSt) (e : Elt) : LSt :=
  ⟨bif g then l.len + 1 else l.len,
   fun j k => bif g && j == l.len then e.has k else l.has j k,
   fun j k => bif g && j == l.len then e.val k else l.val j k⟩

/-- Remove element `i` (later elements shift down), if `g`. -/
@[simp] def del (g : Bool) (l : LSt) (i : Val) : LSt :=
  ⟨bif g then l.len - 1 else l.len,
   fun j k => bif g && i.sle j then l.has (j + 1) k else l.has j k,
   fun j k => bif g && i.sle j then l.val (j + 1) k else l.val j k⟩
end LSt

/-- Element `j` of a literal list (`n` = index of its first entry). -/
@[simp] def litHas (n : Val) : List Elt → Val → Nat → Bool
  | [], _, _ => false
  | e :: es, j, k => bif j == n then e.has k else litHas (n + 1) es j k

@[simp] def litVal (n : Val) : List Elt → Val → Nat → Val
  | [], _, _ => 0
  | e :: es, j, k => bif j == n then e.val k else litVal (n + 1) es j k

/-- Replace the whole list by a literal, if `g`. -/
@[simp] def LSt.reset (g : Bool) (l : LSt) (es : List Elt) : LSt :=
  ⟨bif g then BitVec.ofNat 32 es.length else l.len,
   fun j k => bif g then litHas 0 es j k else l.has j k,
   fun j k => bif g then litVal 0 es j k else l.val j k⟩

/-- NBT list index normalization: negative counts from the end
    (`IndexedElementNode`: `index < 0 ? size + index : index`). -/
@[simp] def nidx (i len : Val) : Val := bif i.slt 0 then len + i else i

/-- `0 ≤ i < len`. -/
@[simp] def inRange (i len : Val) : Bool := (0 : Val).sle i && i.slt len

/-- An entry of the log: an effect the model does not interpret (its text and
    the values it reads), or, not part of Minecraft, a snapshot of what other
    code could see (scores that are not scratch, storage) when a recursive
    function was called (`oracleN`): the soundness theorem compares them. -/
inductive Ev where
  | eff (text : String) (reads : List Val)
  | snap (sc : List Val) (ls : List LSt)

/-- Slot values are an explicit fixed-length list (one entry per slot in
    the shared slot table), so a symbolic write rewrites one list cell and
    a read is a direct projection: the symbolic state stays linear in the
    program size. -/
structure St where
  sc : List Val
  ls : List LSt
  halted : Bool
  out : List (Bool × Ev)
  /-- Not part of Minecraft: a call was cut off at the depth bound of
      `oracleN`, so nothing after it means anything. No effect after that
      counts as happening. -/
  bad : Bool
  /-- Not part of Minecraft: a call (before any cut) broke the entry
      condition its proof assumes (`Mcf.Con`). -/
  fail : Bool

namespace St
@[simp] def get (s : St) (k : Nat) : Val := getAt s.sc k
@[simp] def setIf (s : St) (pc : Bool) (k : Nat) (v : Val) : St :=
  { s with sc := setAt pc s.sc k v }
@[simp] def list (s : St) (r : Nat) : LSt := getL s.ls r
@[simp] def setList (s : St) (r : Nat) (l : LSt) : St :=
  { s with ls := setL s.ls r l }
end St

/-- The normalized index `ix` designates in a list of length `len`. A
    macro index never survives resolution; should one appear, it is read as
    `int.MIN`, which is out of range for every list. -/
@[simp] def normIdx (s : St) (len : Val) : Idx → Val
  | .lit v => nidx (lit v) len
  | .fromEnd n => len - BitVec.ofNat 32 n
  | .slot k => nidx (s.get k) len
  | .macro _ => nidx (lit (-2147483648)) len

/-- The normalized index an element path designates, and whether it is in
    range. -/
@[simp] def locIdx (s : St) (p : EPath) : Val := normIdx s (s.list p.root).len p.idx
@[simp] def locOk (s : St) (p : EPath) : Bool :=
  inRange (locIdx s p) (s.list p.root).len

/-- The element path exists (`countMatching > 0`): in range, and for a
    field, the element is a compound that has it. -/
@[simp] def pathExists (s : St) (p : EPath) : Bool :=
  let l := s.list p.root
  let i := locIdx s p
  match p.field with
  | none => locOk s p
  | some k => locOk s p && l.has i k && !l.has i 0

/-- `data get storage <p> 1`: (numeric value found?, value). An element
    path without a field is numeric iff the element is an int; a compound
    (or a missing element) throws. -/
@[simp] def sread (s : St) (p : EPath) : Bool × Val :=
  let l := s.list p.root
  let i := locIdx s p
  match p.field with
  | none => (locOk s p && l.has i 0, l.val i 0)
  | some k => (locOk s p && l.has i k && !l.has i 0, l.val i k)

/-- `execute store … storage <p> int 1` writing `v` (if `g`). The parent
    must exist; a field is only set on a compound element
    (`CompoundChildNode.setTag`); a failed store is silently dropped
    (`ExecuteCommand.storeData` swallows the exception). -/
@[simp] def swrite (g : Bool) (s : St) (p : EPath) (v : Val) : St :=
  let l := s.list p.root
  let i := locIdx s p
  match p.field with
  | none => s.setList p.root (l.write (g && locOk s p) i (.int v))
  | some k => s.setList p.root (l.wfield (g && locOk s p && !l.has i 0) i k v)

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
  | .assign | .add | .sub | .mul | .min | .max | .swap => false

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
  | .data p => pathExists s p
  | .exists _ => true

/-- The `if`/`unless` subcommands of an `execute`, in order. -/
@[simp] def condsOf : List Sub → List (Bool × Cond)
  | [] => []
  | .cond p c :: rest => (p, c) :: condsOf rest
  | .storeResult _ :: rest | .storeSuccess _ :: rest | .storeElem _ _ :: rest => condsOf rest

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
    command's callback receives (`ExecuteCommand.storeValue`/`storeData`:
    `result` or `success ? 1 : 0`). -/
@[simp] def applyStores (fire : Bool) (r : Val) (ok : Bool) : List Sub → St → St
  | [], s => s
  | .storeResult k :: rest, s => applyStores fire r ok rest (s.setIf fire k r)
  | .storeSuccess k :: rest, s =>
      applyStores fire r ok rest (s.setIf fire k (bif ok then 1 else 0))
  | .storeElem res p :: rest, s =>
      applyStores fire r ok rest (swrite fire s p (bif res then r else bif ok then 1 else 0))
  | .cond _ _ :: rest, s => applyStores fire r ok rest s

/-- Copy macro arguments into their hidden slots (all read before any is
    written), if `pc`. -/
@[simp] def bindArgs (pc : Bool) (src : St) : List (Nat × Nat) → St → St
  | [], s => s
  | (h, a) :: rest, s => bindArgs pc src rest (s.setIf pc h (src.get a))

/-! ### Calls to recursive functions

A call to a function on a call-graph cycle is not inlined: it is run by an
ORACLE `O : Oracle`, `O g s` = the state after `g` runs from `s` (a state
with no effects logged yet, `out = []`). The checker proves equivalence for
EVERY oracle; `Mcf.Equiv` instantiates it with the depth-bounded semantics
`oracleN` and closes the recursion by induction on the depth. -/
abbrev Oracle := String → St → St

/-- Slot list after a call, if `pc`: `rs` (the callee's final slots) else
    the caller's; walks the caller's list, so the shape stays explicit. -/
@[simp] def selSc (pc : Bool) (rs : List Val) (i : Nat) : List Val → List Val
  | [] => []
  | x :: xs => (bif pc then getAt rs i else x) :: selSc pc rs (i + 1) xs

@[simp] def selLs (pc : Bool) (rs : List LSt) (i : Nat) : List LSt → List LSt
  | [] => []
  | l :: ls =>
      ⟨bif pc then (getL rs i).len else l.len,
       fun j k => bif pc then (getL rs i).has j k else l.has j k,
       fun j k => bif pc then (getL rs i).val j k else l.val j k⟩ :: selLs pc rs (i + 1) ls

/-- The caller's state after a call that ended in `r` (if `pc`): the
    callee's slots and lists, the caller's `halted` flag, and the callee's
    effects appended under `pc`. -/
@[simp] def St.sel (pc : Bool) (r s : St) : St :=
  ⟨selSc pc r.sc 0 s.sc, selLs pc r.ls 0 s.ls, s.halted,
   s.out ++ r.out.map fun e => (pc && !s.bad && e.1, e.2), s.bad || (pc && r.bad),
   s.fail || (pc && !s.bad && r.fail)⟩

/-! ### Return values

`execute if function` passes iff the call returned a nonzero value (the
scheduler's "paused" signal), so that value is part of a function's
behaviour. The running function's result lives in a reserved slot (id 0,
`Parse.retName`): 0 on entry, and 0 for `return 0`, for a failure and for a
function that returns nothing (`execute if function` treats them alike;
`store … run function`, which does not, is outside the subset). A `return`
sets it; an ordinary call puts the caller's back afterwards, and a call
under `return run` leaves the callee's. -/

/-- `s` with the result slot set to `v`. Unfolded only on an explicit state
    (`keepRet_mk`), like `haltedTo` below. -/
def St.keepRet (v : Val) (s : St) : St := { s with sc := v :: s.sc.drop 1 }

theorem St.keepRet_mk (v a : Val) (sc c d e f g) :
    St.keepRet v ⟨a :: sc, c, d, e, f, g⟩ = ⟨v :: sc, c, d, e, f, g⟩ := rfl

/-- `s` with its `halted` flag replaced / or-ed with `pc`. Deliberately NOT
    unfolded by the symbolic executor until `s` is an explicit `St.mk`
    (`haltedTo_mk`, `orHalted_mk`): unfolding the record update earlier
    would copy a callee's still-unexecuted `runList` into every field. -/
def St.haltedTo (h : Bool) (s : St) : St := { s with halted := h }
def St.orHalted (pc : Bool) (s : St) : St := { s with halted := s.halted || pc }

theorem St.haltedTo_mk (h : Bool) (a b c d e f) : St.haltedTo h ⟨a, b, c, d, e, f⟩ = ⟨a, b, h, d, e, f⟩ := rfl
theorem St.orHalted_mk (pc : Bool) (a b c d e f) :
    St.orHalted pc ⟨a, b, c, d, e, f⟩ = ⟨a, b, c || pc, d, e, f⟩ := rfl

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

/-- `scoreboard players operation d vars <o> k vars`. `><` swaps; `/=`/`%=`
    by zero throw before writing: target unchanged, result 0. -/
@[simp] def opStep (pc : Bool) (d : Nat) (o : Op) (k : Nat) (s : St) : Outcome :=
  match o with
  | .swap => ⟨(s.setIf pc d (s.get k)).setIf pc k (s.get d), s.get k, true, true⟩
  | .div =>
      let ok := !(s.get k == 0)
      let r := fdiv (s.get d) (s.get k)
      ⟨s.setIf (pc && ok) d r, bif ok then r else 0, ok, true⟩
  | .mod =>
      let ok := !(s.get k == 0)
      let r := fmod (s.get d) (s.get k)
      ⟨s.setIf (pc && ok) d r, bif ok then r else 0, ok, true⟩
  | .assign | .add | .sub | .mul | .min | .max =>
      let r := applyOp o (s.get d) (s.get k)
      ⟨s.setIf pc d r, r, true, true⟩

mutual
/-- One command under path condition `pc`; `O` runs recursive calls. -/
@[simp] def step (O : Oracle) (pc : Bool) : Cmd → St → Outcome
  | .set k v, s => ⟨s.setIf pc k (lit v), lit v, true, true⟩
  | .add k v, s => let r := s.get k + lit v; ⟨s.setIf pc k r, r, true, true⟩
  | .remove k v, s => let r := s.get k - lit v; ⟨s.setIf pc k r, r, true, true⟩
  | .get k, s => ⟨s, s.get k, true, true⟩
  | .op d o k, s => opStep pc d o k s
  | .exec subs c, s =>
      -- Intermediate conditions gate the command; a gated-off chain fires
      -- nothing. Nested `run execute …` composes as one flattened chain.
      let mid := allHold s (condsOf subs)
      let o := step O (pc && mid) c s
      let fired := mid && o.fired
      let r := bif o.ok then o.res else 0
      ⟨applyStores (pc && fired) r o.ok subs o.st, r, o.ok, fired⟩
  | .test subs, s =>
      -- Terminal condition: earlier conditions are forks (gate), the last is
      -- the executable (passes with 1, else throws → callback (false, 0)).
      let cs := condsOf subs
      let mid := initHold s cs
      let t := lastHold s cs
      let r : Val := bif t then 1 else 0
      ⟨applyStores (pc && mid) r t subs s, r, t, mid⟩
  | .ret v, s =>
      ⟨(s.setIf pc 0 (lit v)).orHalted pc, lit v, true, true⟩
  | .retRun c, s =>
      -- `ReturnFromCommandCustomModifier`: once reached, the frame is
      -- discarded BEFORE the inner command runs, so the function returns
      -- whether or not the inner command succeeds.
      -- Its result is the command's.
      let o := step O pc c s
      ⟨(o.st.setIf pc 0 (bif o.fired && o.ok then o.res else 0)).orHalted pc, o.res, o.ok, o.fired⟩
  | .retCall c, s =>
      -- The callee has left its result in the result slot.
      let o := step O pc c s
      ⟨o.st.orHalted pc, o.res, o.ok, o.fired⟩
  | .call _ false binds body, s =>
      -- Macro arguments are substituted when the call starts. A `return`
      -- inside the callee ends the callee only.
      let s1 := bindArgs pc s binds s
      let s' := runList O pc body { s1 with halted := false }
      ⟨(s'.haltedTo s.halted).keepRet (s.get 0), 0, true, true⟩
  | .call _ true binds body, s =>
      let s1 := bindArgs pc s binds s
      let s' := runList O pc body { s1 with halted := false }
      ⟨s'.haltedTo s.halted, 0, true, true⟩
  | .rcall g false binds, s =>
      let s1 := bindArgs pc s binds s
      ⟨(St.sel pc (O g { s1 with halted := !pc, out := [], bad := false, fail := false }) s).keepRet (s.get 0),
       0, true, true⟩
  | .rcall g true binds, s =>
      let s1 := bindArgs pc s binds s
      -- The callee starts `halted` iff the call is gated off (`pc` false):
      -- its result is then masked by `St.sel`, and a concrete evaluator
      -- (`Main.evalOracle`) skips it. `oracleN` resets the flag (`norm`).
      ⟨St.sel pc (O g { s1 with halted := !pc, out := [], bad := false, fail := false }) s, 0, true, true⟩
  | .sget p, s =>
      let r := sread s p
      ⟨s, bif r.1 then r.2 else 0, r.1, true⟩
  | .sset root lits, s =>
      ⟨s.setList root ((s.list root).reset pc (lits.map Lit.toElt)), 0, true, true⟩
  | .sappend root l, s =>
      ⟨s.setList root ((s.list root).append pc l.toElt), 0, true, true⟩
  | .sremove root ix, s =>
      let l := s.list root
      let i := normIdx s l.len ix
      let ok := inRange i l.len
      ⟨s.setList root (l.del (pc && ok) i), bif ok then 1 else 0, ok, true⟩
  | .effect t reads, s =>
      ⟨{ s with out := s.out ++ [(pc && !s.bad, .eff t (reads.map s.get))] }, 0, true, true⟩

/-- Run commands in order under `pc`; once halted, later commands run under
    a false path condition (their effects are masked). -/
@[simp] def runList (O : Oracle) (pc : Bool) : Cmds → St → St
  | .nil, s => s
  | .cons c cs, s => runList O pc cs (step O (pc && !s.halted) c s).st
end

/-! ### Initial state -/

/-- Initial storage contents, uninterpreted: list `r` has length `len0 r`,
    and field `k` of element `j` is `(ih r j k, iv r j k)`; field 1 ("rest")
    is the element's own index. -/
structure Init where
  sc : Nat → Val
  len0 : Nat → Val
  ih : Nat → Val → Nat → Bool
  iv : Nat → Val → Nat → Val

@[simp] def initL (I : Init) (r : Nat) : LSt :=
  ⟨I.len0 r, fun j k => bif k == 1 then true else I.ih r j k,
             fun j k => bif k == 1 then j else I.iv r j k⟩

@[simp] def initLs (I : Init) (r : Nat) : Nat → List LSt
  | 0 => []
  | n + 1 => initL I r :: initLs I (r + 1) n

/-- Run a function body over `n` slots and `nl` lists from a fresh,
    non-halted state. -/
@[simp] def run (O : Oracle) (n nl : Nat) (p : Cmds) (I : Init) : St :=
  runList O true p ⟨initSlots I.sc 0 n, initLs I 0 nl, false, [], false, false⟩

/-! ### Depth-bounded semantics of recursive functions

`mkSt` is an arbitrary non-halted state with `n` slots and `nl` lists and
an empty effect log; `norm` rebuilds a state in that form (`Mcf/Norm.lean`:
on every state execution produces, only the flag, the log and the result slot
change; `step` never changes the lengths). -/

@[simp] def mkLs (len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val) (r : Nat) : Nat → List LSt
  | 0 => []
  | n + 1 => ⟨len0 r, ih r, iv r⟩ :: mkLs len0 ih iv (r + 1) n

@[simp] def mkSt (n nl : Nat) (sc len0 : Nat → Val) (ih : Nat → Val → Nat → Bool)
    (iv : Nat → Val → Nat → Val) : St :=
  ⟨initSlots sc 0 n, mkLs len0 ih iv 0 nl, false, [], false, false⟩

/-- Slots on entry to a function: the caller's, with nothing returned yet
    (slot 0, see "Return values"). -/
def entry (sc : Nat → Val) (k : Nat) : Val := bif k == 0 then 0 else sc k

def norm (n nl : Nat) (s : St) : St :=
  mkSt n nl (entry (getAt s.sc)) (fun r => (getL s.ls r).len) (fun r => (getL s.ls r).has)
    (fun r => (getL s.ls r).val)

/-- A callee's final state as its caller sees it: exactly `n` slots, and no
    `halted` flag (`St.sel` keeps the caller's). -/
def tidy (n : Nat) (r : St) : St := ⟨initSlots (getAt r.sc) 0 n, r.ls, false, r.out, r.bad, false⟩

@[simp] def memN : List Nat → Nat → Bool
  | [], _ => false
  | d :: ds, k => (k == d) || memN ds k

/-- `0` in the slots of `I`, and everywhere if the call is gated off (`h`). -/
@[simp] def maskSc (h : Bool) (I : List Nat) (i : Nat) : List Val → List Val
  | [] => []
  | v :: vs => (bif h || memN I i then 0 else v) :: maskSc h I (i + 1) vs

/-- What other code can see at a call: `hid` = the scratch slots. -/
def snapOf (hid : List Nat) (s : St) : Bool × Ev := (true, .snap (maskSc false hid 0 s.sc) s.ls)

/-- `r` with a snapshot of the call's entry state in front. -/
def St.logged (r : St) (hid : List Nat) (s : St) : St := { r with out := snapOf hid s :: r.out }

/-- The result of a call past the depth bound: meaningless, and marked so. -/
def lost (n : Nat) : St := ⟨initSlots (fun _ => 0) 0 n, [], false, [], true, false⟩

/-- The oracle that runs a recursive function's body `E g` with recursion
    depth at most `d`; a deeper call is `lost`. Either way the call's entry
    state is logged. A call that is gated off (`halted` on entry, see
    `step`'s `.rcall`) is computed too, but `St.sel` drops its result and
    marks its log as not happening. A run that terminates is the depth-`d`
    one, with `bad` unset, for all large `d`; an endless one is `bad` at every
    depth, and its log up to there grows with `d`. -/
def oracleN (n nl : Nat) (hid : List Nat) (E : String → Cmds) : Nat → Oracle
  | 0 => fun _ s => (lost n).logged hid s
  | d + 1 => fun g s =>
      (tidy n (runList (oracleN n nl hid E d) true (E g) (norm n nl s))).logged hid s

/-! ### Observational equality of storage lists (used by `Mcf.Equiv`) -/

/-- Field `k` of element `j` agrees. -/
@[simp] def fieldEq (a b : LSt) (j : Val) (k : Nat) : Bool :=
  (a.has j k == b.has j k) && (!a.has j k || a.val j k == b.val j k)

@[simp] def fieldsEq (a b : LSt) (j : Val) : List Nat → Bool
  | [] => true
  | k :: ks => fieldEq a b j k && fieldsEq a b j ks

/-- Element `j` agrees: same kind; an int's value, or a compound's rest
    (field 1) and named fields. -/
@[simp] def cellEq (a b : LSt) (flds : List Nat) (j : Val) : Bool :=
  (a.has j 0 == b.has j 0) &&
  (bif a.has j 0 then a.val j 0 == b.val j 0
   else fieldEq a b j 1 && fieldsEq a b j flds)

end Mcf
