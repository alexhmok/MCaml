import Mcf.Syntax

/-
  Strict parser for the stage-1 subset, plus the resolver that inlines
  `function mcaml:<g>` calls (non-recursive only) and interns score holders
  to slot ids shared by the reference and the candidate.

  Anything outside the subset is an error naming the offending line, so the
  checker never silently ignores a command. Only the `vars` objective is
  accepted.
-/
namespace Mcf.Parse

instance {ε α} [DecidableEq ε] [DecidableEq α] : DecidableEq (Except ε α)
  | .ok a, .ok b => if h : a = b then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .error a, .error b => if h : a = b then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .ok _, .error _ => isFalse (by intro e; cases e)
  | .error _, .ok _ => isFalse (by intro e; cases e)

/-- Slot table: slot id = index into `names`. -/
abbrev Tab := Array String

abbrev P := StateT Tab (Except String)

def intern (n : String) : P Nat := do
  let t ← get
  match t.findIdx? (· == n) with
  | some i => pure i
  | none => set (t.push n); pure t.size

def fail {α} (msg : String) : P α := throw msg

def int32Min : Int := -2147483648
def int32Max : Int := 2147483647

def parseInt (s : String) : P Int :=
  match s.toInt? with
  | some v =>
      if int32Min ≤ v ∧ v ≤ int32Max then pure v
      else fail s!"integer out of 32-bit range: {s}"
  | none => fail s!"expected integer, got '{s}'"

def holder (n obj : String) : P Nat := do
  if obj != "vars" then fail s!"unsupported objective '{obj}' (only 'vars')"
  intern n

def parseOp : String → P Op
  | "=" => pure .assign | "+=" => pure .add | "-=" => pure .sub
  | "*=" => pure .mul | "/=" => pure .div | "%=" => pure .mod
  | "<" => pure .min | ">" => pure .max | "><" => pure .swap
  | o => fail s!"unknown scoreboard operation '{o}'"

def parseCmp : String → Option Cmp
  | "=" => some .eq | "<" => some .lt | "<=" => some .le
  | ">" => some .gt | ">=" => some .ge | _ => none

/-- `N`, `N..`, `..N`, `N..M`. -/
def parseRange (s : String) : P (Option Int × Option Int) := do
  match s.splitOn ".." with
  | [a] => let v ← parseInt a; pure (some v, some v)
  | [a, b] =>
      let lo ← if a.isEmpty then pure none else some <$> parseInt a
      let hi ← if b.isEmpty then pure none else some <$> parseInt b
      if lo.isNone ∧ hi.isNone then fail s!"empty range '{s}'"
      match lo, hi with
      | some l, some h =>
          -- vanilla: "Min cannot be bigger than max" (whole file fails to load)
          if l > h then fail s!"range min > max '{s}' (vanilla rejects the file)"
      | _, _ => pure ()
      pure (lo, hi)
  | _ => fail s!"bad range '{s}'"

/-- `add`/`remove` amounts are `IntegerArgumentType.integer(0)`: a negative
    amount makes vanilla reject the WHOLE function file at load time
    (confirmed on the 26.3 server). -/
def parseAmount (s : String) : P Int := do
  let v ← parseInt s
  if v < 0 then fail s!"negative add/remove amount {v} (vanilla rejects the file)"
  pure v

mutual
/-- Parse one command from its tokens; must consume all of them. -/
partial def parseCmd : List String → P Cmd
  | ["scoreboard", "players", "set", n, o, v] => do
      let k ← holder n o; pure (.set k (← parseInt v))
  | ["scoreboard", "players", "add", n, o, v] => do
      let k ← holder n o; pure (.add k (← parseAmount v))
  | ["scoreboard", "players", "remove", n, o, v] => do
      let k ← holder n o; pure (.remove k (← parseAmount v))
  | ["scoreboard", "players", "get", n, o] => do
      pure (.get (← holder n o))
  | ["scoreboard", "players", "operation", d, o1, op, s, o2] => do
      let dk ← holder d o1; let o ← parseOp op; let sk ← holder s o2
      pure (.op dk o sk)
  | ["return", v] => do pure (.ret (← parseInt v))
  | "return" :: "run" :: rest => do pure (.retRun (← parseCmd rest))
  | ["function", f] =>
      if f.startsWith "mcaml:" then pure (.call (f.drop 6).toString [])
      else fail s!"unsupported function namespace '{f}'"
  | "execute" :: rest => parseExec [] rest
  | "say" :: rest =>
      if rest.isEmpty then fail "empty say" else pure (.effect (" ".intercalate ("say" :: rest)))
  | toks@("data" :: "modify" :: "storage" :: _ :: _ :: mode :: "value" :: _ :: _) =>
      if mode == "set" || mode == "append" then pure (.effect (" ".intercalate toks))
      else fail s!"unsupported storage write mode '{mode}'"
  | ["data", "remove", "storage", sid, path] =>
      pure (.effect (" ".intercalate ["data", "remove", "storage", sid, path]))
  | toks => fail s!"unsupported command: {" ".intercalate toks}"

/-- Accumulate `execute` subcommands until `run` or end of line. -/
partial def parseExec (acc : List Sub) : List String → P Cmd
  | [] =>
      -- Without `run`, the chain must END in a condition (it is the
      -- executable); `execute store …` alone is an incomplete command.
      match acc with
      | .cond .. :: _ => pure (.exec acc.reverse none)
      | _ => fail "execute without run must end in an if/unless condition"
  | "run" :: rest => do
      let c ← parseCmd rest
      match c, acc.any (fun | .storeResult _ | .storeSuccess _ => true | _ => false) with
      | .call .., true => fail "execute store … run function is unsupported (stage 1)"
      | _, _ => pure (.exec acc.reverse (some c))
  | "store" :: mode :: "score" :: n :: o :: rest => do
      let k ← holder n o
      match mode with
      | "result" => parseExec (.storeResult k :: acc) rest
      | "success" => parseExec (.storeSuccess k :: acc) rest
      | m => fail s!"unknown store mode '{m}'"
  | pol :: "score" :: a :: o1 :: "matches" :: r :: rest => do
      let p ← polarity pol
      let k ← holder a o1
      let (lo, hi) ← parseRange r
      parseExec (.cond p (.matches k lo hi) :: acc) rest
  | pol :: "score" :: a :: o1 :: c :: b :: o2 :: rest => do
      let p ← polarity pol
      match parseCmp c with
      | some cmp =>
          let ka ← holder a o1; let kb ← holder b o2
          parseExec (.cond p (.cmp ka cmp kb) :: acc) rest
      | none => fail s!"unknown comparison '{c}'"
  | toks => fail s!"unsupported execute subcommand: {" ".intercalate toks}"

partial def polarity : String → P Bool
  | "if" => pure true
  | "unless" => pure false
  | s => fail s!"expected if/unless, got '{s}'"
end

/-- A line is a command unless blank or a `#` comment. Macro lines (`$…`)
    are rejected (stage 1 has no macros). -/
def parseFile (text : String) : P (List Cmd) := do
  let mut out := #[]
  for raw in text.splitOn "\n" do
    let l := raw.trimAscii.toString
    if l.isEmpty || l.startsWith "#" then continue
    if l.startsWith "$" then fail s!"macro lines are unsupported (stage 1): {l}"
    let toks := (l.splitOn " ").filter (· ≠ "")
    match (parseCmd toks).run (← get) with
    | .ok (c, t) => set t; out := out.push c
    | .error e => fail s!"{e}\n  in line: {l}"
  return out.toList

def lookup (files : List (String × String)) (f : String) : P String :=
  match files.find? (·.1 == f) with
  | some (_, t) => pure t
  | none => fail s!"no file for function mcaml:{f}"

mutual
/-- Inline every call. `stack` = functions being expanded (recursion check). -/
partial def resolveCmd (files : List (String × String)) (stack : List String) :
    Cmd → P Cmd
  | .call g _ => do
      if stack.contains g then fail s!"recursive call to mcaml:{g} (stage 1 inlines calls)"
      let body ← resolveFn files (g :: stack) g
      pure (.call g body)
  | .exec subs (some c) => do pure (.exec subs (some (← resolveCmd files stack c)))
  | .retRun c => do pure (.retRun (← resolveCmd files stack c))
  | c => pure c

partial def resolveFn (files : List (String × String)) (stack : List String)
    (f : String) : P (List Cmd) := do
  let text ← lookup files f
  let cmds ← parseFile text
  cmds.mapM (resolveCmd files stack)
end

/-- Resolve the reference and the candidate entry points against one shared
    slot table (reference first, so its slot ids are stable). -/
def resolvePair (refFiles candFiles : List (String × String)) (f : String) :
    Except String (List Cmd × List Cmd × Tab) :=
  match (do
      let r ← resolveFn refFiles [f] f
      let c ← resolveFn candFiles [f] f
      pure (r, c)).run #[] with
  | .ok ((r, c), t) => .ok (r, c, t)
  | .error e => .error e

def resolveOne (files : List (String × String)) (f : String) :
    Except String (List Cmd × Tab) :=
  match (resolveFn files [f] f).run #[] with
  | .ok (r, t) => .ok (r, t)
  | .error e => .error e

end Mcf.Parse
