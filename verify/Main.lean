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

/-- The files `<name>.<ext>` of `dir`. -/
def loadExt (dir : System.FilePath) (ext : String) : IO (List (String × String)) := do
  if !(← dir.isDir) then return []
  let mut out := []
  for e in ← dir.readDir do
    if e.path.extension == some ext then
      if let some stem := e.path.fileStem then out := (stem, ← IO.FS.readFile e.path) :: out
  return out

/-- The largest set of functions without effects that calls only itself. -/
partial def quietSet (E : String → Cmds) (q : List String) : List String :=
  let q' := q.filter fun g => callsAllL true q.contains (E g)
  if q'.length == q.length then q else quietSet E q'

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
def depthMarker : String := "<recursion depth exhausted>"  -- (as in diff_sim.py)

partial def evalOracle (n nl : Nat) (E : String → Cmds) (d : Nat) (g : String) (s : St) : St :=
  if s.halted then s
  else if d == 0 then { s with out := [(true, .eff depthMarker [])] }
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
        let said := (s.out.filter (·.1)).filterMap fun
          | (_, .eff txt vs) =>
            some (if vs.isEmpty then txt else txt ++ " " ++ " ".intercalate (vs.map (toString ∘ toSigned)))
          | _ => none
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
    -- (With hints the two sides may call different functions, or fewer.)
    let hinted := !(← loadExt candDir "sum").isEmpty ||
      (← loadDir candDir).any fun f => (f.2.splitOn "\n").any fun l => l.trimAscii.toString.startsWith "#! "
    if !hinted && (Print.effectTexts r != Print.effectTexts c ||
        bodies.any (fun (_, rb, cb) => Print.effectTexts rb != Print.effectTexts cb)) then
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
    let sumFiles ← loadExt candDir "sum"
    let fns := bodies.map (·.1)
    let sumsHere := sumFiles.filter fun x => fns.contains x.1
    match Parse.resolveHints t candAll sumsHere (fn :: fns) with
    | .error e => unsupported e
    | .ok (hints, sums) =>
    let hint := fun h => ((hints.find? (·.1 == h)).map (·.2)).getD {}
    let cs : ConL := fns.filterMap fun h =>
      let x := hint h
      if x.like.isNone && x.given.isEmpty then none else some (h, x.like.getD h, x.given)
    if let some (g, _) := sums.find? (·.2.1.rank.isNone) then
      return ← unsupported s!"{g}.sum: a closed form needs a line '#! decreases <score>'"
    let ss : SumL := sums.map fun (g, h, code) => (g, ⟨h.given, code, h.rank.getD 0⟩)
    let likeOf := fun h => ((cs.find? (·.1 == h)).map (·.2.1)).getD h
    if let some h := (cs.map (·.2.1)).find? (!fns.contains ·) then
      return ← unsupported s!"a hint names the function '{h}', which is not a recursive function of the reference"
    -- `MCF_DEAD=1`: recursive functions may leave their scratch slots
    -- different (`mcequiv.py` retries that way).
    let guess := Scan.guessDead t bodies likeOf (ss.map (·.1))
    IO.eprintln s!"dead-slots: {(guess.map (·.2.2.length)).foldl (· + ·) 0}"
    let ds : DeadL := if useDead then guess else []
    let plan := planOf bodies ds cs ss
    let conOf := fun h => plan.con h
    let D := plan.dead
    let strict := strict plan
    let q := quietSet (bodyOf true bodies) fns
    let listThm := fun (name lhs : String) (vals : List String) (dflt : String) =>
      if nb == 0 then "" else
      -- (One equation of lists: `Decidable` of a long conjunction exceeds the
      -- instance depth at about 20 functions.)
      let names := ", ".intercalate (fns.map (·.quote))
      s!"theorem {name}s : [{names}].map ({lhs}) = [{", ".intercalate vals}] := by\n  native_decide\n" ++
      "\n".intercalate ((List.range nb).map fun i =>
        s!"@[mc_dead] theorem {name}{i} : {lhs} {bodies[i]!.1.quote} = {vals[i]!} :=\n" ++
        s!"  congrArg (fun l => l.getD {i} {dflt}) {name}s") ++ "\n"
    let sumDefs := "\n".intercalate ((List.range ss.length).flatMap fun i => Print.chain s!"sm{i}" ss[i]!.2.code)
    let sumLit := fun i => s!"⟨{Print.pre ss[i]!.2.pre}, sm{i}_0, {ss[i]!.2.rank}⟩"
    let sumVal := fun g => match ss.findIdx? (·.1 == g) with
      | some i => s!"some {sumLit i}"
      | none => "none"
    let conLit := fun (c : Con) => s!"⟨{c.fn.quote}, {Print.pre c.pre}⟩"
    let planThm := listThm "dead" "plan.dead" (fns.map fun g => reprStr (D g)) "([], [])" ++
      listThm "con" "plan.con" (fns.map fun h => conLit (conOf h)) "⟨\"\", []⟩" ++
      listThm "sum" "plan.sum" (fns.map sumVal) "none"
    let ansThm := "\n".intercalate ((List.range ss.length).map fun i =>
      let (g, ⟨p, _, rank⟩) := ss[i]!
      let gi := (fns.idxOf? g).getD 0
      s!"@[mc_dead] theorem ans{i} (O : Oracle) (s : St) (j : Nat → Val) : answer {t.slots.size} {t.roots.size} plan O {g.quote} s j =\n" ++
      s!"    blendR {t.slots.size} {reprStr (D g).2} (mix {t.slots.size} {t.roots.size} (allHold (norm {t.slots.size} {t.roots.size} s) {Print.pre p})\n" ++
      s!"      (runList noO true sm{i}_0 (norm {t.slots.size} {t.roots.size} s)) (O {g.quote} (dull {reprStr (D g).1} s))) j := by\n" ++
      s!"  rw [answer_some sum{gi}, dead{gi}]")
    let bodyEqs := "\n".intercalate ((List.range nb).map fun i =>
      s!"@[mc_dead] theorem rbody{i} : rbodies {bodies[i]!.1.quote} = rb{i}_0 := rfl")
    let self := fun i => same i && conOf bodies[i]!.1 == ⟨bodies[i]!.1, []⟩ && callsAllL false strict bodies[i]!.2.1
    let unroll := fun (h : Parse.Hint) => match h.unroll with
      | some (g, k) => (g.quote, toString k)
      | none => ("\"\"", "0")
    let N := s!"{t.slots.size} {t.roots.size}"
    let bodyThms := (List.range nb).map fun i =>
      let h := bodies[i]!.1
      let c := conOf h
      let gi := (fns.idxOf? c.fn).getD i
      let (u, k) := unroll (hint h)
      s!"theorem body{i} : BodyRel {N} plan {!same i} rbodies {u} {k} {reprStr (D c.fn).2} {Print.pre c.pre} rb{gi}_0 {cname i} := by\n" ++
      if self i && k == "0" then "  exact bodyRel_self (by native_decide)\n"
      else s!"  mc_body [Cmds.ofList] {budget}\n"
    let selfThms := (List.range ds.length).map fun i =>
      let (g, I, U) := ds[i]!
      let gi := (fns.idxOf? g).getD 0
      s!"theorem self{i} : plan.dead {g.quote} = ({reprStr I}, {reprStr U}) := dead{gi}\n" ++
      if I.isEmpty then "" else
      s!"theorem selfRel{i} : SelfRel {N} plan {reprStr I} {reprStr U} rb{gi}_0 := by\n  mc_body [Cmds.ofList] {budget}\n"
    let sumThms := (List.range ss.length).map fun i =>
      let (g, ⟨p, _, rank⟩) := ss[i]!
      let gi := (fns.idxOf? g).getD 0
      let (u, k) := unroll sums[i]!.2.1
      s!"theorem sumRel{i} : SumRel {N} plan rbodies {u} {k} {reprStr (D g).2} {Print.pre p} rb{gi}_0 sm{i}_0 := by\n  mc_body [Cmds.ofList] {budget}\n" ++
      s!"theorem termRel{i} : TermRel {N} {g.quote} {Print.pre p} {rank} rb{gi}_0 := by\n  mc_body [Cmds.ofList] {budget}\n"
    let cases := fun (hyp list : String) (m : Nat) (pf : Nat → String) =>
      if m == 0 then s!"    intro x {hyp}; simp only [{list}, List.mem_nil_iff] at {hyp}"
      else s!"    intro x {hyp}\n    simp only [{list}, List.mem_cons, List.mem_nil_iff, or_false] at {hyp}\n" ++
        s!"    rcases {hyp} with {" | ".intercalate (List.replicate m "rfl")}\n" ++
        "\n".intercalate ((List.range m).map fun i => s!"    · {pf i}")
    let bodiesOkPf := "  refine ⟨?_, ?_, ?_⟩\n  ·" ++
      (cases "hx" "ds" ds.length fun i => if ds[i]!.2.1.isEmpty then "exact Or.inl rfl"
        else s!"exact Or.inr (by rw [self{i}]; exact selfRel{i})").drop 3 ++ "\n  ·" ++
      (cases "hx" "bodies" nb fun i =>
        let (u, k) := unroll (hint bodies[i]!.1)
        let gi := (fns.idxOf? (conOf bodies[i]!.1).fn).getD i
        s!"exact ⟨{!same i}, {u}, {k}, by rw [con{i}]; show BodyRel _ _ _ _ _ _ _ (plan.dead _).2 _ _ _; rw [dead{gi}]; exact body{i}⟩").drop 3 ++ "\n  ·" ++
      (cases "hx" "ss" ss.length fun i =>
        let (u, k) := unroll sums[i]!.2.1
        let gi := (fns.idxOf? ss[i]!.1).getD 0
        s!"exact ⟨⟨{u}, {k}, by rw [dead{gi}]; exact sumRel{i}⟩, termRel{i}, {reprStr q}, by native_decide, by native_decide⟩").drop 3
    let bad := Scan.violations t r c bodies likeOf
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
/-- The reference's bodies. -/
abbrev rbodies : String → Cmds := bodyOf true bodies
/-! How the two sides' functions correspond (Mcf/Dead.lean): dead slots
    (ignored on entry, arbitrary on exit), which reference function a
    candidate function stands for and under which entry condition, and
    closed forms. -/
def ds : DeadL := {reprStr ds}
def cs : ConL := {"[" ++ ", ".intercalate (cs.map fun (h, g, p) => s!"({h.quote}, {g.quote}, {Print.pre p})") ++ "]"}
{sumDefs}
def ss : SumL := {"[" ++ ", ".intercalate ((List.range ss.length).map fun i => s!"({ss[i]!.1.quote}, {sumLit i})") ++ "]"}
def plan : Plan := planOf bodies ds cs ss
{planThm}
{ansThm}
{bodyEqs}

/-- Everything the parser/resolver must produce, checked in ONE
    `native_decide` (each one compiles code). -/
theorem checks : Parse.resolvePair {modular} {useDead} refFiles candFiles {fn.quote} = .ok (ref, cand, tab, bodies) ∧
    Scan.violations tab ref cand bodies (fun h => ((planOf bodies ds cs ss).con h).fn) = [] ∧
    obs = Scan.obsSlots {fn.quote} tab ref bodies ∧ consts = constSlots tab.slots ∧
    roots = List.range tab.roots.size ∧ flds = fieldIds tab ∧ 0 < tab.slots.size ∧
    scratchOnly (Scan.hidSlots tab) ds = true ∧
    tab.slots.size = {n} ∧ tab.roots.size = {nl} := by
  native_decide

theorem equiv : EquivSpec {n} {nl} plan true rbodies {(unroll (hint fn)).1} {(unroll (hint fn)).2} ref cand obs consts roots flds := by
  {tac}

{"\n".intercalate (selfThms ++ sumThms ++ bodyThms)}
theorem bodiesOk : BodiesOk {n} {nl} bodies plan ds ss := by
{bodiesOkPf}

theorem verified : Verified refFiles candFiles {fn.quote} :=
  ⟨{modular}, {useDead}, ref, cand, tab, obs, consts, roots, flds, bodies, ds, cs, ss, true,
    {(unroll (hint fn)).1}, {(unroll (hint fn)).2}, checks.1, checks.2.1, checks.2.2.1,
    checks.2.2.2.1, checks.2.2.2.2.1, checks.2.2.2.2.2.1, checks.2.2.2.2.2.2.1,
    checks.2.2.2.2.2.2.2.1,
    by rw [checks.2.2.2.2.2.2.2.2.1, checks.2.2.2.2.2.2.2.2.2]; exact equiv,
    by rw [checks.2.2.2.2.2.2.2.2.1, checks.2.2.2.2.2.2.2.2.2]; exact bodiesOk⟩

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
