import Mcf
import Mcf.Print

/-!
`mcverify` — command-line front end.

  mcverify slots DIR FN
      Print the slot table (one name per line) for FN resolved in DIR, or
      `UNSUPPORTED: <reason>` and exit 3.

  mcverify eval DIR FN
      Concrete execution. Each stdin line is a trial `name=val name=val …`
      (unlisted slots start at 0, `$c256` at 256); prints one line per trial
      with the final value of every slot, `name=val …`, in slot-id order, then
      a TAB and the executed effect texts (`say …`, storage writes) joined by
      U+001F.

  mcverify scan DIR FN
      What the static scan (Mcf/Scan.lean) concludes about FN: the slots it
      may write, those it may test while unset, and the scratch slots among
      its writes that count as dead when it returns (for dead_regs.py).

  mcverify gen REFDIR CANDDIR FN OUT.lean [BUDGET]
      Write the proof file for `Verified refFiles candFiles FN`. CANDDIR
      overlays REFDIR (a candidate may replace just FN's file). Exit 3 if
      either side is outside the supported subset; exit 4 (printing
      `EFFECTS_MISMATCH` then the slot table) if the two sides' effect-text
      sequences differ, which the stage-1 spec can never accept; exit 5
      (`UNSAFE: <reasons>`, then the slot table) if a side condition fails (Mcf/Scan.lean). Otherwise
      prints the slot table.

Orchestration (run Lean, classify the result, confirm counterexamples) lives
in `verify/mcequiv.py`.
-/
open Mcf

def loadDir (dir : System.FilePath) : IO (List (String × String)) := do
  if !(← dir.isDir) then return []
  let mut out := []
  for e in ← dir.readDir do
    if e.path.extension == some "mcfunction" then
      if let some stem := e.path.fileStem then
        out := (stem, ← IO.FS.readFile e.path) :: out
  return out

/-- `b` overrides `a` by function name. -/
def overlay (a b : List (String × String)) : List (String × String) :=
  b ++ a.filter (fun p => !(b.any (·.1 == p.1)))

def toSigned (v : Val) : Int := v.toInt

def parseTrial (line : String) : Except String (List (String × String)) :=
  (line.splitOn " ").filter (· ≠ "") |>.mapM fun tok =>
    match tok.splitOn "=" with
    | [n, v] => .ok (n, v)
    | _ => .error s!"bad assignment '{tok}'"

def unsupported (msg : String) : IO UInt32 := do
  IO.println s!"UNSUPPORTED: {msg.replace "\n" " | "}"
  return 3

/-- `@<sid>/<name>` for the root key `<sid> <name>`. -/
def rootToken (key : String) : String := "@" ++ key.replace " " "/"

/-- Concrete initial state from a trial: slots `name=int` (unlisted: 0,
    `$c256` = 256), lists `@<sid>/<name>=[snbt,…]` (unlisted: empty).
    Fields of trial compounds that the program never mentions are interned
    too (they become named fields), so element "rest" is always empty. -/
def initOf (t0 : Parse.Tab) (assign : List (String × String)) :
    Except String (Init × Parse.Tab) := do
  let mut t := t0
  let mut lists : List (Nat × List Lit) := []
  for (n, v) in assign do
    match t.roots.findIdx? (fun k => rootToken k == n) with
    | some r =>
        match (Parse.parseLitList v).run t with
        | .ok (ls, t') => t := t'; lists := (r, ls) :: lists
        | .error e => throw e
    | none =>
        -- A list this side never mentions (mcequiv.py runs both sides on
        -- one state): nothing here can read it.
        if v.toInt?.isNone && !(n.startsWith "@" && v.startsWith "[") then throw s!"bad value in '{n}={v}'"
  let tab := t
  let sc := fun k =>
    let n := tab.slots[k]?.getD ""
    match assign.find? (·.1 == n) with
    | some (_, v) => BitVec.ofInt 32 (v.toInt?.getD 0)
    | none => if n == "$c256" then 256 else 0
  let elems (r : Nat) : List Elt := ((lists.find? (·.1 == r)).map (·.2)).getD [] |>.map Lit.toElt
  let nth (r : Nat) (j : Val) : Option Elt := (elems r)[j.toNat]?
  let init : Init := {
    sc := sc
    len0 := fun r => BitVec.ofNat 32 (elems r).length
    ih := fun r j k => match nth r j with | some e => e.has k | none => false
    iv := fun r j k => match nth r j with | some e => e.val k | none => 0 }
  return (init, tab)

def showList (t : Parse.Tab) (l : LSt) : String :=
  let n := (toSigned l.len).toNat
  let el := fun (j : Nat) =>
    let jv := BitVec.ofNat 32 j
    if l.has jv 0 then s!"{toSigned (l.val jv 0)}"
    else
      let fs := (List.range t.fieldNames.size).filterMap fun i =>
        let k := i + 2
        if l.has jv k then some s!"{t.fieldNames[i]!}:{toSigned (l.val jv k)}" else none
      let rest := if l.has jv 1 then [s!"~{toSigned (l.val jv 1)}"] else []
      "{" ++ ",".intercalate (fs ++ rest) ++ "}"
  "[" ++ ",".intercalate ((List.range n).map el) ++ "]"

def cmdSlots (dir fn : String) : IO UInt32 := do
  match Parse.resolveOne (← loadDir dir) fn with
  | .error e => unsupported e
  | .ok (_, t, _) => t.slots.forM IO.println; t.roots.forM (IO.println ∘ rootToken); return 0

/-- `oracleN`, without building the slot list of a result nobody reads. -/
partial def evalOracle (n nl : Nat) (E : String → Cmds) (d : Nat) (g : String) (s : St) : St :=
  if s.halted then s
  else if d == 0 then { s with out := [(true, depthMarker, [])] }
  else runList (evalOracle n nl E (d - 1)) true (E g) (norm n nl s)

def cmdEval (dir fn : String) : IO UInt32 := do
  match Parse.resolveOne (← loadDir dir) fn with
  | .error e => unsupported e
  | .ok (prog, t0, bodies) =>
    let body := fun g => ((bodies.find? (·.1 == g)).map (·.2)).getD .nil
    -- Recursive calls run at depth ≤ `MCF_EVAL_DEPTH` (default 10⁶, far past
    -- any chain limit; `diff_sim.py` lowers it so a random cyclic object
    -- graph, which the sim aborts at its chain limit anyway, ends quickly).
    let depth := ((← IO.getEnv "MCF_EVAL_DEPTH").bind (·.toNat?)).getD 1000000
    let stdin ← IO.getStdin
    repeat
      let line ← stdin.getLine
      if line.isEmpty then break
      match parseTrial line.trimAscii.toString >>= fun a => initOf t0 a |>.map (·, a) with
      | .error e => IO.eprintln e; return 1
      | .ok ((init, t), _) =>
        let O := evalOracle t.slots.size t.roots.size body depth
        let s := run O t.slots.size t.roots.size prog init
        let outs := (List.range t.slots.size).map fun k => s!"{t.slots[k]!}={toSigned (s.get k)}"
        let said := (s.out.filter (·.1)).map fun (_, txt, vs) =>
          if vs.isEmpty then txt else txt ++ " " ++ " ".intercalate (vs.map (toString ∘ toSigned))
        let lists := (List.range t.roots.size).map fun r =>
          s!"{rootToken t.roots[r]!}={showList t (s.list r)}"
        IO.println (" ".intercalate outs ++ "\t" ++ "\u001f".intercalate said ++ "\t" ++
          " ".intercalate lists)
        (← IO.getStdout).flush
    return 0

/-- The static scan's claims about FN, for `fuzz.py scan`. -/
def cmdScan (dir fn : String) : IO UInt32 := do
  match Parse.resolveOne (← loadDir dir) fn with
  | .error e => unsupported e
  | .ok (p, t, bodies) =>
    let E := fun g => ((bodies.find? (·.1 == g)).map (·.2)).getD .nil
    let clob := fun g => (Scan.total E (E g)).1.writes
    let (u, reach) := Scan.total E p
    let walks := (p :: (reach.map E)).map (Scan.runWalk t.slots.size clob)
    let names := fun (ks : List Nat) => " ".intercalate (ks.eraseDups.map (t.slots[·]!))
    IO.println s!"writes: {names u.writes}"
    let obs := Scan.obsSlots fn t p (bodies.map fun (g, b) => (g, b, b))
    IO.println s!"dead: {names (u.writes.filter fun k =>
      Scan.isScratch t.slots[k]! && !obs.contains k && !(t.slots[k]!.startsWith "@") &&
      !(t.slots[k]!.startsWith "$macro:"))}"
    IO.println s!"tests: {names (walks.flatMap fun s => s.tests.map (·.slot))}"
    return 0

def leanFiles (fs : List (String × String)) : String :=
  "[\n  " ++ ",\n  ".intercalate (fs.map fun (n, t) => s!"({n.quote}, {t.quote})") ++ "]"

def strArr (a : Array String) : String := "#[" ++ ", ".intercalate (a.toList.map String.quote) ++ "]"

def cmdGen (refDir candDir fn out : String) (bud : Option String) : IO UInt32 := do
  let refAll ← loadDir refDir
  let candAll := overlay refAll (← loadDir candDir)
  -- Opaque calls to functions with the same file on both sides (modular),
  -- unless `MCF_INLINE=1` (`mcequiv.py` retries that way when a modular
  -- check fails: it needs the states at each call to be equal).
  let modular := (← IO.getEnv "MCF_INLINE") != some "1"
  let useDead := (← IO.getEnv "MCF_DEAD") == some "1"
  match Parse.resolvePair modular useDead refAll candAll fn with
  | .error e => unsupported e
  | .ok (r, c, t, bodies) =>
    -- For mcequiv.py: how many oracle calls are to non-recursive functions.
    let isRec := fun g => Parse.onCycle refAll g || Parse.onCycle candAll g
    IO.eprintln s!"opaque-calls: {(bodies.filter fun b => !isRec b.1).length}"
    let obs := Scan.obsSlots fn t r bodies
    -- For mcequiv.py: the slots that may differ.
    let hidden := (List.range t.slots.size).filter (!obs.contains ·)
    IO.eprintln s!"unobserved: {" ".intercalate (hidden.map (t.slots[·]!))}"
    if Print.effectTexts r != Print.effectTexts c ||
        bodies.any (fun (_, rb, cb) => Print.effectTexts rb != Print.effectTexts cb) then
      IO.println "EFFECTS_MISMATCH"
      t.slots.forM IO.println
      return 4
    -- Embed only the files each side actually reaches.
    let used (all : List (String × String)) (p : Cmds) (bs : List Cmds) :=
      let ns := fn :: Print.calledNames p ++ bodies.map (·.1) ++ bs.flatMap Print.calledNames
      let ns := ns ++ Parse.reachAll all ((p :: bs).flatMap Parse.scheduledNames) []
      all.filter (fun f => ns.contains f.1)
    let rf := used refAll r (bodies.map (·.2.1))
    let cf := used candAll c (bodies.map (·.2.2))
    let budget := bud.getD "10"
    let nb := bodies.length
    -- A body that resolved to the same commands on both sides (an opaque
    -- callee whose own callees are opaque too) is printed once and proved
    -- by `rfl`.
    -- `MCF_NO_RFL=1` (selfcheck.py) proves them with `mc_body` anyway, so a
    -- self-check still measures the tactic.
    let noRfl := (← IO.getEnv "MCF_NO_RFL") == some "1"
    let same := fun i => let (_, rb, cb) := bodies[i]!; !noRfl && decide (rb = cb)
    let cname := fun i => if same i then s!"rb{i}_0" else s!"cb{i}_0"
    let bodyDefs := (List.range nb).flatMap fun i =>
      let (_, rb, cb) := bodies[i]!
      Print.chain s!"rb{i}" rb ++ (if same i then [] else Print.chain s!"cb{i}" cb)
    let bodiesLit := "[" ++ ", ".intercalate ((List.range nb).map fun i =>
      s!"({bodies[i]!.1.quote}, rb{i}_0, {cname i})") ++ "]"
    -- `MCF_DEAD=1`: recursive functions may leave their scratch slots
    -- different (`mcequiv.py` retries that way).
    let guess := Scan.guessDead t bodies
    IO.eprintln s!"dead-slots: {(guess.map (·.2.2.length)).foldl (· + ·) 0}"
    let ds := if useDead then guess else []
    let D := deadOf bodies ds
    let deadThm := if nb == 0 then "" else
      -- (One equation of lists: `Decidable` of a long conjunction exceeds the
      -- instance depth at about 20 functions.)
      let names := ", ".intercalate ((List.range nb).map fun i => bodies[i]!.1.quote)
      let vals := ", ".intercalate ((List.range nb).map fun i => reprStr (D bodies[i]!.1))
      s!"theorem deads : [{names}].map dead = [{vals}] := by\n  native_decide\n" ++
      "\n".intercalate ((List.range nb).map fun i =>
        s!"@[mc_dead] theorem dead{i} : dead {bodies[i]!.1.quote} = {reprStr (D bodies[i]!.1)} :=\n" ++
        s!"  congrArg (fun l => l.getD {i} ([], [])) deads")
    let self := fun i => same i && strict D bodies[i]!.1 && callsAllL (strict D) bodies[i]!.2.1
    let bodyThms := (List.range nb).map fun i =>
      let g := bodies[i]!.1.quote
      s!"theorem body{i} : BodyRel {t.slots.size} {t.roots.size} dead (dead {g}).1 (dead {g}).2 rb{i}_0 {cname i} := by\n  rw [dead{i}]\n" ++
      if self i then "  exact bodyRel_self (by native_decide)\n"
      else s!"  mc_body [Cmds.ofList] {budget}\n"
    let bodiesOkPf := if nb == 0 then
        "  intro b hb\n  simp only [bodies, List.mem_nil_iff] at hb"
      else
        "  intro b hb\n  simp only [bodies, List.mem_cons, List.mem_nil_iff, or_false] at hb\n" ++
        s!"  rcases hb with {" | ".intercalate (List.replicate nb "rfl")}\n" ++
        "\n".intercalate ((List.range nb).map (s!"  · exact body{·}"))
    let bad := Scan.violations t r c bodies
    if !bad.isEmpty then
      IO.println s!"UNSAFE: {"; ".intercalate bad}"
      t.slots.forM IO.println
      return 5
    let consts := constSlots t.slots
    let roots := List.range t.roots.size
    let flds := fieldIds t
    let tac := match bud with
      | some b => s!"mc_equiv [ref, cand, obs, consts, roots, flds] {b}"
      | none => "mc_equiv [ref, cand, obs, consts, roots, flds]"
    let constsLit := "[" ++ ", ".intercalate (consts.map fun (k, v) => s!"({k}, {v.toNat}#32)") ++ "]"
    let n := t.slots.size
    let nl := t.roots.size
    let src := s!"import Mcf
open Mcf

set_option maxHeartbeats 0
set_option maxRecDepth 100000

/-! Generated by `mcverify gen` for function `{fn}`. Slot table:
{"\n".intercalate ((List.range n).map fun k => s!"  {k} = {(t.slots[k]!.replace "-/" "-_/").replace "/-" "/_-"}")}
Storage lists:
{"\n".intercalate ((List.range nl).map fun k => s!"  {k} = {t.roots[k]!}")}
-/

def refFiles : List (String × String) := {leanFiles rf}
def candFiles : List (String × String) := {leanFiles cf}

{"\n".intercalate (Print.chain "ref" r)}
{"\n".intercalate (Print.chain "cand" c)}
{"\n".intercalate bodyDefs}
@[simp] def ref : Cmds := ref_0
@[simp] def cand : Cmds := cand_0
def tab : Parse.Tab := \{ slots := {strArr t.slots}, roots := {strArr t.roots}, fieldNames := {strArr t.fieldNames}, records := {strArr t.records} }
@[simp] def obs : List Nat := {obs}
@[simp] def consts : List (Nat × Val) := {constsLit}
@[simp] def roots : List Nat := {roots}
@[simp] def flds : List Nat := {flds}
/-- Recursive functions: (name, reference body, candidate body). -/
def bodies : List (String × Cmds × Cmds) := {bodiesLit}
/-- Their dead slots (Mcf/Dead.lean): ignored on entry, arbitrary on exit. -/
def ds : List (String × List Nat × List Nat) := {reprStr ds}
def dead : Dead := deadOf bodies ds
{deadThm}

/-- Everything the parser/resolver must produce, checked in ONE
    `native_decide` (each one compiles code). -/
theorem checks : Parse.resolvePair {modular} {useDead} refFiles candFiles {fn.quote} = .ok (ref, cand, tab, bodies) ∧
    Scan.violations tab ref cand bodies = [] ∧
    obs = Scan.obsSlots {fn.quote} tab ref bodies ∧ consts = constSlots tab.slots ∧
    roots = List.range tab.roots.size ∧ flds = fieldIds tab ∧
    tab.slots.size = {n} ∧ tab.roots.size = {nl} := by
  native_decide

theorem equiv : EquivSpec {n} {nl} dead ref cand obs consts roots flds := by
  {tac}

{"\n".intercalate bodyThms}
theorem bodiesOk : BodiesOk {n} {nl} bodies dead := by
{bodiesOkPf}

theorem verified : Verified refFiles candFiles {fn.quote} :=
  ⟨{modular}, {useDead}, ref, cand, tab, obs, consts, roots, flds, bodies, ds, checks.1, checks.2.1, checks.2.2.1,
    checks.2.2.2.1, checks.2.2.2.2.1, checks.2.2.2.2.2.1,
    by rw [checks.2.2.2.2.2.2.1, checks.2.2.2.2.2.2.2]; exact equiv,
    by rw [checks.2.2.2.2.2.2.1, checks.2.2.2.2.2.2.2]; exact bodiesOk⟩

#print axioms verified
"
    IO.FS.writeFile out src
    t.slots.forM IO.println
    return 0
def main (args : List String) : IO UInt32 := do
  match args with
  | ["slots", dir, fn] => cmdSlots dir fn
  | ["eval", dir, fn] => cmdEval dir fn
  | ["scan", dir, fn] => cmdScan dir fn
  | ["gen", r, c, fn, out] => cmdGen r c fn out none
  | ["gen", r, c, fn, out, b] => cmdGen r c fn out (some b)
  | _ =>
    IO.eprintln "usage: mcverify (slots DIR FN | eval DIR FN | scan DIR FN | gen REFDIR CANDDIR FN OUT.lean [BUDGET])"
    return 2
