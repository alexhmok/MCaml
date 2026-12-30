import Mcf.Parse

/-
  Static side conditions of `Verified` (Mcf/Equiv.lean): properties the
  state-equality theorem cannot express, decided by one linear walk over
  each resolved program.

  1. Scratch registers. A caller keeps values in the registers it believes
     its callee leaves alone and does not save them (call windows, see
     CLAUDE.md), so the candidate may only write scratch slots that the
     reference may write too (`regViolations`).
  2. Unset scores. The model gives every slot a value; the game does not. An
     unset score reads as 0 in `operation`/`add`/`remove` (which creates
     it), which the model covers (it quantifies over all values), but it
     fails every condition and `scoreboard players get`. A candidate may
     test a slot only where it is known to be set, or where the reference
     reads it too without having set it (`unsetViolations`). For slots the
     compiler sets before use (`compilerSet`) that is evidence that the slot
     is set. Any other score (named in a `cmd!`) may be tested unset on
     purpose, so there the unset score must behave like some VALUE, which
     the theorem covers (`actsLikeValue`).
  3. Storage lists. A list that is created or tested has a ghost slot that
     says whether it exists (`Parse.addGhosts`); for the compiler's own lists
     the model assumes they exist. The candidate may only touch lists the
     reference touches (`rootViolations`), and keeps the reference's
     existence tests (`existViolations`).

  The walk is conservative: a violation means "not shown to be safe".
-/
namespace Mcf.Scan

/-- `$r<N>`: a register of the caller/callee's shared pool. -/
def isReg (n : String) : Bool :=
  n.startsWith "$r" && n.length > 2 && ((n.drop 2).all Char.isDigit)

/-- Slots MCaml's runtime conventions make dead at function exit. -/
def isScratch (n : String) : Bool :=
  isReg n || n == "$arr_result" || n == "$arr_set_val" || n == "$fmul_t" ||
  n == "$code" || n.startsWith "$apply_arg_" || n.startsWith "$macro:" ||
  n.startsWith "@mcaml:tmp/"

/-! ### The walk -/

/-- A condition known to have held, with the versions (write counts) of the
    slots it reads at the time it was tested (for storage: one global
    count). Two atoms are equal only if they talk about the same values. -/
structure Atom where
  pol : Bool
  cond : Cond
  vers : List Nat
  deriving DecidableEq, Repr, Inhabited

/-- `slot` is read where it is not known to be set; `ctx` holds there. -/
structure Ev where
  ctx : List Atom
  slot : Nat
  deriving DecidableEq, Repr, Inhabited

structure S where
  /-- Slots set on every path. -/
  always : Array Bool
  /-- `(ctx, k)`: `k` is set if `ctx` held. -/
  facts : List (List Atom × Nat) := []
  ver : Array Nat
  sver : Nat := 0
  /-- Possibly-unset slots that a condition / `get` / display tests. -/
  tests : List Ev := []
  /-- Possibly-unset slots read in any way (includes `tests`). -/
  reads : List Ev := []
  /-- What was set at each `return` of the function being walked. -/
  exits : List (Array Bool × List (List Atom × Nat)) := []

abbrev M := StateM S

def subset (a b : List Atom) : Bool := a.all b.contains

def known (s : S) (ctx : List Atom) (k : Nat) : Bool :=
  s.always.getD k false || s.facts.any fun f => f.2 == k && subset f.1 ctx

/-- Record that `k` is set if `ctx` held. Two facts that differ only in the
    polarity of one atom merge (both arms of an `if` set `k`). -/
partial def learn (ctx : List Atom) (k : Nat) : M Unit := do
  let s ← get
  if known s ctx k then return
  if ctx.isEmpty then
    set { s with always := s.always.setIfInBounds k true, facts := s.facts.filter (·.2 != k) }
    return
  for a in ctx do
    let rest := ctx.filter (· != a)
    if known s ({ a with pol := !a.pol } :: rest) k then
      learn rest k
      return
  set { s with facts := (ctx, k) :: s.facts }

def bump (k : Nat) : M Unit := modify fun s => { s with ver := s.ver.modify k (· + 1) }
def bumpStorage : M Unit := modify fun s => { s with sver := s.sver + 1 }

def write (ctx : List Atom) (k : Nat) : M Unit := do bump k; learn ctx k

def read (test : Bool) (ctx : List Atom) (k : Nat) : M Unit := do
  let s ← get
  if known s ctx k then return
  let e : Ev := ⟨ctx, k⟩
  set { s with reads := e :: s.reads, tests := if test then e :: s.tests else s.tests }
  -- From here on it is set: `operation` creates it; for a test this is
  -- what the event asks for.
  learn ctx k

def idxSlots : Idx → List Nat
  | .slot k => [k]
  | _ => []

def condSlots : Cond → List Nat
  | .matches k _ _ => [k]
  | .cmp a _ b => [a, b]
  | .data p => idxSlots p.idx
  | .exists _ => []

def atomOf (s : S) (pol : Bool) (c : Cond) : Atom :=
  let sv := match c with | .data _ => [s.sver] | _ => []
  ⟨pol, c, (condSlots c).map (s.ver.getD · 0) ++ sv⟩

/-- Test the conditions of `subs` in order; returns the contexts after all
    of them and after all but the last. -/
def walkConds (ctx : List Atom) (subs : List Sub) : M (List Atom × List Atom) := do
  let mut cur := ctx
  let mut prev := ctx
  for s in subs do
    if let .cond p c := s then
      for k in condSlots c do read true cur k
      let a := atomOf (← get) p c
      prev := cur
      if !cur.contains a then cur := cur ++ [a]
  return (cur, prev)

def walkStores (ctx : List Atom) (subs : List Sub) : M Unit := do
  for s in subs do
    match s with
    | .storeResult k | .storeSuccess k => write ctx k
    | .storeElem _ p => (idxSlots p.idx).forM (read true ctx); bumpStorage
    | .cond .. => pure ()

def noteExit : M Unit := modify fun s => { s with exits := (s.always, s.facts) :: s.exits }

mutual
/-- Walk one command; returns the context under which its result reaches an
    enclosing `store`. `clob g` = the slots an opaque call to `g` may write. -/
partial def walkCmd (clob : String → List Nat) (ctx : List Atom) : Cmd → M (List Atom)
  | .set k _ => do write ctx k; return ctx
  | .add k _ | .remove k _ => do read false ctx k; write ctx k; return ctx
  | .get k => do read true ctx k; return ctx
  | .op d o k => do
      read false ctx k
      if o != .assign then read false ctx d
      write ctx d
      if o == .swap then write ctx k
      return ctx
  | .exec subs c => do
      let (c1, _) ← walkConds ctx subs
      let fire ← walkCmd clob c1 c
      walkStores fire subs
      return fire
  | .test subs => do
      let (_, fire) ← walkConds ctx subs
      walkStores fire subs
      return fire
  | .ret _ => do noteExit; return ctx
  | .retRun c | .retCall c => do
      let s ← get
      let r ← walkCmd clob ctx c
      noteExit
      -- What follows runs only if this did not: nothing `c` did has happened
      -- there. (`Mcf.step`: `return run` halts whatever `c` does.)
      modify ({ · with always := s.always, facts := s.facts, ver := s.ver, sver := s.sver })
      return r
  | .call _ _ binds body => do
      for (h, a) in binds do read true ctx a; write ctx h
      let outer := (← get).exits
      modify ({ · with exits := [] })
      walk clob ctx body
      -- After the call: what every way out of the callee had set.
      modify fun s =>
        let always := (Array.range s.always.size).map fun k =>
          s.always.getD k false && s.exits.all fun e => e.1.getD k false
        let facts := s.facts ++ (List.range s.always.size).filterMap fun k =>
          if s.always.getD k false && !always.getD k false then some ([], k) else none
        let inExit := fun (e : Array Bool × List (List Atom × Nat)) (f : List Atom × Nat) =>
          e.1.getD f.2 false || e.2.any fun g => g.2 == f.2 && subset g.1 f.1
        { s with
          always := always
          facts := if s.exits.isEmpty then s.facts
            else facts.filter fun f => s.exits.all (inExit · f)
          exits := outer }
      return ctx
  | .rcall g _ binds => do
      for (h, a) in binds do read true ctx a; write ctx h
      (clob g).forM bump
      bumpStorage
      return ctx
  | .sget p => do (idxSlots p.idx).forM (read true ctx); return ctx
  | .sset .. | .sappend .. => do bumpStorage; return ctx
  | .sremove _ i => do (idxSlots i).forM (read true ctx); bumpStorage; return ctx
  | .effect _ reads => do reads.forM (read true ctx); return ctx

partial def walk (clob : String → List Nat) (ctx : List Atom) (cs : Cmds) : M Unit :=
  cs.toList.forM fun c => discard (walkCmd clob ctx c)
end

/-! ### What a program may write / touch -/

structure Use where
  writes : List Nat := []
  roots : List Nat := []
  calls : List String := []
  deriving Inhabited

def subUse : Sub → Use
  | .storeResult k | .storeSuccess k => { writes := [k] }
  | .storeElem _ p | .cond _ (.data p) => { roots := [p.root] }
  | .cond _ (.exists r) => { roots := [r] }
  | .cond .. => {}

def Use.join (a b : Use) : Use :=
  ⟨b.writes.foldl (fun l x => l.insert x) a.writes, b.roots.foldl (fun l x => l.insert x) a.roots,
   b.calls.foldl (fun l x => l.insert x) a.calls⟩

/-- `deep`: look into inlined callees. -/
partial def useOf (deep : Bool) (cs : Cmds) : Use := cs.toList.foldl (fun u c => u.join (go c)) {}
where
  go : Cmd → Use
    | .set k _ | .add k _ | .remove k _ => { writes := [k] }
    | .op d o k => { writes := if o == .swap then [d, k] else [d] }
    | .exec subs c => (subs.map subUse).foldl Use.join (go c)
    | .test subs => (subs.map subUse).foldl Use.join {}
    | .retRun c | .retCall c => go c
    | .call _ _ binds b =>
        ({ writes := binds.map (·.1) } : Use).join (if deep then useOf deep b else {})
    | .rcall g _ binds => { writes := binds.map (·.1), calls := [g] }
    | .sget p => { roots := [p.root] }
    | .sset r _ | .sappend r _ | .sremove r _ => { roots := [r] }
    | .get _ | .ret _ | .effect .. => {}

/-- Everything `u` may do, opaque callees included (`E` = their bodies). -/
partial def closure (E : String → Cmds) (todo : List String) (u : Use) (seen : List String) :
    Use × List String :=
  match todo with
  | [] => (u, seen)
  | g :: rest =>
      if seen.contains g then closure E rest u seen
      else
        let v := useOf true (E g)
        closure E (v.calls ++ rest) (u.join v) (g :: seen)

/-- Total effect of `p` and the opaque functions it reaches. -/
def total (E : String → Cmds) (p : Cmds) : Use × List String :=
  let u := useOf true p
  closure E u.calls u []

def runWalk (n : Nat) (clob : String → List Nat) (p : Cmds) : S :=
  ((walk clob [] p).run { always := .replicate n false, ver := .replicate n 0 }).2

/-- Lists in the order a program uses them; `true` = an existence test
    (`if|unless data storage <list>`). -/
partial def rootOrder (cs : Cmds) : List (Nat × Bool) := cs.toList.flatMap go
where
  sub : Sub → List (Nat × Bool)
    | .cond _ (.exists r) => [(r, true)]
    | .storeElem _ p | .cond _ (.data p) => [(p.root, false)]
    | _ => []
  go : Cmd → List (Nat × Bool)
    | .exec subs c => subs.flatMap sub ++ go c
    | .test subs => subs.flatMap sub
    | .retRun c | .retCall c => go c
    | .call _ _ _ b => rootOrder b
    | .sget p => [(p.root, false)]
    | .sset r _ | .sappend r _ | .sremove r _ => [(r, false)]
    | _ => []

/-! ### The conditions -/

abbrev Bodies := List (String × Cmds × Cmds)

def sideOf (ref : Bool) (bs : Bodies) (g : String) : Cmds :=
  match bs.find? (·.1 == g) with
  | some (_, r, c) => if ref then r else c
  | none => .nil

def quoteAll (t : Parse.Tab) (ks : List Nat) : String :=
  ", ".intercalate (ks.map (t.slots[·]!))

def regViolations (t : Parse.Tab) (ref cand : Cmds) (bs : Bodies) : List String :=
  let r := (total (sideOf true bs) ref).1.writes
  let c := (total (sideOf false bs) cand).1.writes
  let bad := c.filter fun k =>
    let n := t.slots[k]!
    isScratch n && !n.startsWith "$macro:" && !r.contains k
  if bad.isEmpty then []
  else [s!"writes scratch registers the reference never writes (a caller may keep live values there): {quoteAll t bad}"]

def rootViolations (t : Parse.Tab) (ref cand : Cmds) (bs : Bodies) : List String :=
  let r := (total (sideOf true bs) ref).1.roots
  let c := (total (sideOf false bs) cand).1.roots
  let bad := c.filter (!r.contains ·)
  if bad.isEmpty then []
  else [s!"uses storage the reference never uses (it may not exist): {", ".intercalate (bad.map (t.roots[·]!))}"]

/-- A reference that tests whether a list exists before using it says that
    it may not; the model assumes it does, so a candidate that skips the
    test would look equivalent. -/
def existViolations (t : Parse.Tab) (ref cand : Cmds) (bs : Bodies) (like : String → String) : List String :=
  let one := fun (r c : Cmds) =>
    let ro := rootOrder r
    let co := rootOrder c
    (List.range t.roots.size).filter fun k =>
      ((ro.find? (·.1 == k)).map (·.2)) == some true &&
      ((co.find? (·.1 == k)).map (·.2)) == some false
  let bad := (one ref cand ++ bs.flatMap fun (g, _, c) => one (sideOf true bs (like g)) c).eraseDups
  if bad.isEmpty then []
  else [s!"uses a list without the reference's test that it exists: {", ".intercalate (bad.map (t.roots[·]!))}"]

/-- Slots compiled code never reads unset. -/
def compilerSet (n : String) : Bool :=
  isScratch n || Parse.helperSlots.contains n || n == "$ret" || n == "$arr_idx" || n == "$objpool_next" || n == "$scratch_next" ||
  ["param_", "$ref_", "$region_save_"].any fun (p : String) => n.startsWith p

/-- Slots no condition finds unset: the constant every program sets at load,
    and ghosts, which are not scores (0 = the thing is not set). -/
def neverUnset (n : String) : Bool := n == "$c256" || n.startsWith "@set/"

/-- How a program reads slot `k`. -/
structure Reads where
  ranges : List (Option Int × Option Int) := []
  /-- In `operation` / `add` / `remove`, where unset reads as 0. -/
  arith : Bool := false
  /-- In a comparison, `get`, a display or an index: unset acts like no value. -/
  other : Bool := false
  deriving Inhabited

def Reads.join (a b : Reads) : Reads :=
  ⟨a.ranges ++ b.ranges, a.arith || b.arith, a.other || b.other⟩

partial def readsOf (k : Nat) (cs : Cmds) : Reads := cs.toList.foldl (fun u c => u.join (go c)) {}
where
  idx (i : Idx) : Reads := { other := (idxSlots i).contains k }
  cond : Cond → Reads
    | .matches a lo hi => if a == k then { ranges := [(lo, hi)] } else {}
    | c => { other := (condSlots c).contains k }
  sub : Sub → Reads
    | .cond _ c => cond c
    | .storeElem _ p => idx p.idx
    | _ => {}
  go : Cmd → Reads
    | .add a _ | .remove a _ => { arith := a == k }
    | .op a o b => { arith := b == k || (o != .assign && a == k) }
    | .get a => { other := a == k }
    | .exec subs c => (subs.map sub).foldl Reads.join (go c)
    | .test subs => (subs.map sub).foldl Reads.join {}
    | .retRun c | .retCall c => go c
    | .call _ _ binds b =>
        ({ other := binds.any (·.2 == k) } : Reads).join (readsOf k b)
    | .rcall _ _ binds => { other := binds.any (·.2 == k) }
    | .sget p => idx p.idx
    | .sremove _ i => idx i
    | .effect _ rs => { other := rs.contains k }
    | .set .. | .ret _ | .sset .. | .sappend .. => {}

/-- Some value fails every condition on the slot and reads as 0 where an
    unset score does. The candidates are 0 and the neighbours of the range
    ends: if any value is outside every range, one of these is. -/
def actsLikeValue (u : Reads) : Bool :=
  let out := fun (v : Int) => -2147483648 ≤ v && v ≤ 2147483647 && u.ranges.all fun (lo, hi) =>
    !(lo.all (fun l => decide (l ≤ v)) && hi.all (fun h => decide (v ≤ h)))
  !u.other && if u.arith then out 0 else
    (0 :: u.ranges.flatMap fun (lo, hi) => (lo.map (· - 1)).toList ++ (hi.map (· + 1)).toList).any out

/-- Unsafe tests of `cand`, given everything `ref` reads without having set. -/
def unsafeTests (t : Parse.Tab) (ref cand : S) : List Nat :=
  (cand.tests.filter fun e =>
    !neverUnset t.slots[e.slot]! &&
    compilerSet t.slots[e.slot]! &&
    -- A parameter the reference reads at all is one every caller passes.
    !ref.reads.any fun a => a.slot == e.slot &&
      (t.slots[e.slot]!.startsWith "param_" || subset a.ctx e.ctx)).map (·.slot) |>.eraseDups

def unsetViolations (t : Parse.Tab) (ref cand : Cmds) (bs : Bodies) (like : String → String) : List String :=
  let n := t.slots.size
  let er := sideOf true bs
  let ec := sideOf false bs
  let cr := fun g => (total er (er g)).1.writes
  let cc := fun g => (total ec (ec g)).1.writes
  let refReach := (total er ref).2
  let candReach := (total ec cand).2
  -- Everything that runs, also what is the same on both sides: a proof may
  -- use what such a body's conditions imply (`given`, closed forms,
  -- unrolling, dead slots), and an unset score need not obey that.
  let all := [ref, cand] ++ bs.flatMap fun (_, r, c) => [r, c]
  let acts := fun k => actsLikeValue ((all.map (readsOf k)).foldl Reads.join {})
  let one := fun (fn : String) (r c : S) =>
    -- Scores a `cmd!` may test unset, on either side: dropping a test
    -- that every value passes is as wrong as adding one.
    let user := (r.tests ++ c.tests).map (·.slot) |>.eraseDups |>.filter fun k =>
      !neverUnset t.slots[k]! && !compilerSet t.slots[k]! && !acts k
    let bad := (unsafeTests t r c ++ user).eraseDups
    if bad.isEmpty then []
    else [s!"{fn}may test a score that is not set (a condition on an unset score is false): {quoteAll t bad}"]
  let none' : S := { always := #[], ver := #[] }
  one "" (runWalk n cr ref) (runWalk n cc cand) ++
  -- What only the reference calls (a loop the candidate replaced).
  (bs.filter fun b => refReach.contains b.1 && !candReach.contains b.1).flatMap (fun (g, rb, _) =>
    one s!"{g}: " (runWalk n cr rb) none') ++
  (bs.filter fun b => candReach.contains b.1).flatMap fun (g, _, cb) =>
    -- A function only the candidate calls gets no benefit of the doubt.
    -- (One that stands for a reference function under another name is entered
    -- in the states that one is entered in, `Mcf.Con`.)
    one s!"{g}: " (if refReach.contains (like g) then runWalk n cr (er (like g)) else none')
      (runWalk n cc cb)

/-- All side conditions; `[]` = the candidate satisfies them. `like h` = the
    reference function that the candidate's `h` stands for (`Mcf.Con`). -/
def violations (t : Parse.Tab) (ref cand : Cmds) (bs : Bodies) (like : String → String) : List String :=
  regViolations t ref cand bs ++ rootViolations t ref cand bs ++
  existViolations t ref cand bs like ++ unsetViolations t ref cand bs like

/-! ### Observable slots -/

def digitsAfter (sep n : String) : Bool :=
  match n.splitOn sep with
  | _ :: tl@(_ :: _) => let d := tl.getLast!; !d.isEmpty && d.all Char.isDigit
  | _ => false

/-- `f` runs in its caller's register frame: a save/restore helper
    (`_call<N>`), an outlined arm (`__arm<N>`), or any function whose
    reference reads a register it has not written. Its registers are
    results, not scratch. -/
def sharesFrame (f : String) (t : Parse.Tab) (ref : Cmds) (bs : Bodies) : Bool :=
  let er := sideOf true bs
  let s := runWalk t.slots.size (fun g => (total er (er g)).1.writes) ref
  digitsAfter "_call" f || digitsAfter "__arm" f ||
    s.reads.any fun e => e.ctx.isEmpty && isReg t.slots[e.slot]!

/-- The slots that must end equal: everything but scratch; in a function
    that shares its caller's frame, all but macro plumbing; and
    `$arr_result` when the reference writes it ITSELF (the runtime getters
    return their value there; no other function writes it directly). -/
def obsSlots (f : String) (t : Parse.Tab) (ref : Cmds) (bs : Bodies) : List Nat :=
  let shared := sharesFrame f t ref bs
  -- (A macro entry point is one call: `Parse.resolveFn`.)
  let top := match ref with
    | .cons (.retCall (.call _ _ _ b)) .nil => b
    | _ => ref
  let own := (useOf false top).writes
  (List.range t.slots.size).filter fun i =>
    let n := t.slots[i]!
    !isScratch n || (n == "$arr_result" && own.contains i) ||
      (shared && !n.startsWith "$macro:" && !n.startsWith "@mcaml:tmp/")

/-- The slots nobody else may read while a function runs, so that a snapshot
    at a call (`oracleN`) leaves out: scratch, and the returned value so far
    (slot 0), which is not a score. -/
def hidSlots (t : Parse.Tab) : List Nat :=
  0 :: (List.range t.slots.size).filter fun i => isScratch t.slots[i]!

/-! ### Dead slots of recursive functions (a guess, not trusted) -/

/-- For Mcf/Dead.lean: the scratch slots each function in `bs` that reaches a
    changed body may leave different (`U`), and those whose entry values it
    ignores (`I ⊆ U`). A wrong guess fails the proof. -/
def guessDead (t : Parse.Tab) (bs : Bodies) (like : String → String) (summed : List String) : List (String × List Nat × List Nat) :=
  let er := sideOf true bs
  let ec := sideOf false bs
  let n := t.slots.size
  let clobR := fun g => (total er (er g)).1.writes
  let clobC := fun g => (total ec (ec g)).1.writes
  -- The candidate's functions that stand for `g`.
  let twins := fun g => (bs.map (·.1)).filter (like · == g)
  let changed := fun g =>
    ((total er (er g)).2 ++ [g]).any (fun g' => summed.contains g' || !decide (er g' = ec g')) ||
    (twins g).any fun h => h != g || ((total ec (ec h)).2.any fun g' => !decide (er g' = ec g'))
  let own := (bs.filter fun b => like b.1 == b.1).map fun (g, _) =>
    let sides := runWalk n clobR (er g) :: (twins g).map fun h => runWalk n clobC (ec h)
    (g, (sides.flatMap fun (s : S) => s.reads.map fun (e : Ev) => e.slot).eraseDups,
      ((useOf true (er g)).writes ++ (twins g).flatMap fun h => (useOf true (ec h)).writes).eraseDups)
  -- Live on entry: read before written, here or in a callee.
  let step := fun (live : List (String × List Nat)) => own.map fun (g, rd, wr) =>
    let calls := (useOf true (er g)).calls ++ (twins g).flatMap fun h => (useOf true (ec h)).calls.map like
    let below := calls.flatMap fun c => ((live.find? fun (p : String × List Nat) => p.1 == c).map Prod.snd).getD []
    (g, (rd ++ below.filter (!wr.contains ·)).eraseDups)
  let live := (List.range bs.length).foldl (fun l _ => step l) ([] : List (String × List Nat))
  (own.filter (changed ·.1)).map fun (g, rd, wr) =>
    -- (What a save/restore helper writes, it restores for its caller.)
    let mine := if sharesFrame g t (er g) bs then wr
      else wr.filter (t.slots[·]! == "$arr_result")
    let u := (clobR g ++ (twins g).flatMap clobC).eraseDups.filter fun k =>
      isScratch t.slots[k]! && !mine.contains k
    let lv := ((live.find? fun (p : String × List Nat) => p.1 == g).map Prod.snd).getD []
    (g, u.filter (!lv.contains ·), u)

end Mcf.Scan
