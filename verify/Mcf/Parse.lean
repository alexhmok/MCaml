import Mcf.Syntax
import Mcf.Sem

/-
  Strict parser for the supported subset, plus the resolver that inlines
  `function mcaml:<g>` calls (non-recursive only), binds macro arguments,
  and interns score holders, storage lists and compound field names to ids
  shared by the reference and the candidate.

  Anything outside the subset is an error naming the offending line, so the
  checker never silently ignores a command. Only the `vars` objective is
  accepted.

  Storage paths (`storage <ns:id> <path>`):
  * `name[i]`, `name[i].f` (i an integer or a macro `$(m)`): an element of
    the storage LIST `<ns:id> name`;
  * `name` alone: the whole list (`set value [...]`, `append value …`,
    `if data`);
  * `name.f` (no index): a scalar int field, modelled as a slot named
    `@<ns:id>/name.f` (e.g. `mcaml:tmp args.idx`, the macro-argument
    record).
  A name used both as a list and as a scalar record is rejected.
-/
namespace Mcf.Parse

instance {ε α} [DecidableEq ε] [DecidableEq α] : DecidableEq (Except ε α)
  | .ok a, .ok b => if h : a = b then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .error a, .error b => if h : a = b then isTrue (by rw [h]) else isFalse (by intro e; cases e; exact h rfl)
  | .ok _, .error _ => isFalse (by intro e; cases e)
  | .error _, .ok _ => isFalse (by intro e; cases e)

/-- Interning tables: id = index (field id = index + 2, see `Mcf.Sem`). -/
structure Tab where
  slots : Array String := #[]
  roots : Array String := #[]
  fieldNames : Array String := #[]
  records : Array String := #[]
  deriving DecidableEq, Repr, Inhabited

/-- What `resolvePair` produces. Instance search gives up on the nested
    product in one go, so its decidable equality is built in steps (the
    generated proof file `native_decide`s an equation about it). -/
abbrev Bodies := List (String × Cmds × Cmds)
instance : DecidableEq Bodies := inferInstance
instance : DecidableEq (Tab × Bodies) := inferInstance
instance : DecidableEq (Cmds × Tab × Bodies) := inferInstance
instance : DecidableEq (Cmds × Cmds × Tab × Bodies) := inferInstance

/-- The hidden result slot (`Mcf.Sem`, "Return values"): id 0. No score
    holder can have this name (`holder`). -/
def retName : String := "@return/frame.val"

abbrev P := StateT Tab (Except String)

def fail {α} (msg : String) : P α := throw msg

def internIn (a : Array String) (n : String) : Nat × Array String :=
  match a.findIdx? (· == n) with
  | some i => (i, a)
  | none => (a.size, a.push n)

def intern (n : String) : P Nat := do
  let t ← get
  let (i, a) := internIn t.slots n
  set { t with slots := a }; pure i

def internRoot (n : String) : P Nat := do
  let t ← get
  if t.records.contains n then fail s!"storage '{n}' used both as a list and as a record"
  let (i, a) := internIn t.roots n
  set { t with roots := a }; pure i

def internRecord (n : String) : P Unit := do
  let t ← get
  if t.roots.contains n then fail s!"storage '{n}' used both as a list and as a record"
  let (_, a) := internIn t.records n
  set { t with records := a }

def internField (n : String) : P Nat := do
  let t ← get
  let (i, a) := internIn t.fieldNames n
  set { t with fieldNames := a }; pure (i + 2)

def int32Min : Int := -2147483648
def int32Max : Int := 2147483647

def parseInt (s : String) : P Int :=
  match s.toInt? with
  | some v =>
      -- Only the canonical spelling: `String.toInt?` takes `1_0` and `+5`,
      -- which make vanilla reject the whole file, as SNBT does `007`.
      if toString v != s then fail s!"integer '{s}' is not in canonical form"
      else if int32Min ≤ v ∧ v ≤ int32Max then pure v
      else fail s!"integer out of 32-bit range: {s}"
  | none => fail s!"expected integer, got '{s}'"

def holder (n obj : String) : P Nat := do
  if obj != "vars" then fail s!"unsupported objective '{obj}' (only 'vars')"
  if n.startsWith "@" || n.startsWith "$macro:" then fail s!"score holder '{n}' is reserved"
  -- `*` is every tracked score, not a slot.
  if n.isEmpty || n == "*" then fail s!"unsupported score holder '{n}'"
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

/-! ### Storage paths -/

def isIdentChar (c : Char) : Bool := c.isAlphanum || c == '_'

def isIdent (s : String) : Bool := !s.isEmpty && s.all isIdentChar

/-- Resource locations (functions, storage ids) are lowercase; vanilla
    rejects a file naming any other. -/
def isLowerIdent (s : String) : Bool := isIdent s && s.all (!·.isUpper)

/-- A parsed storage path. -/
inductive SPath where
  | list (root : Nat)
  | elem (p : EPath)
  | scalar (slot : Nat)

/-- `storage <sid> <path>`; `macroOk` allows `[$(m)]` indices. -/
def parsePath (sid path : String) (macroOk : Bool) : P SPath := do
  if !(sid.startsWith "mcaml:") || !(isLowerIdent (sid.drop 6).toString) then
    fail s!"unsupported storage id '{sid}'"
  -- name ( '[' idx ']' )? ( '.' field )?
  let (name, rest) := match path.splitOn "[" with
    | [n] => (n, none)
    | [n, r] => (n, some r)
    | _ => (path, some "")
  match rest with
  | none =>
      match name.splitOn "." with
      | [n] =>
          if !isIdent n then fail s!"bad storage path '{path}'"
          pure (.list (← internRoot s!"{sid} {n}"))
      | [n, f] =>
          if !isIdent n || !isIdent f then fail s!"bad storage path '{path}'"
          internRecord s!"{sid} {n}"
          pure (.scalar (← intern s!"@{sid}/{n}.{f}"))
      | _ => fail s!"unsupported storage path '{path}'"
  | some r =>
      if !isIdent name then fail s!"bad storage path '{path}'"
      match r.splitOn "]" with
      | [ix, tl] =>
          let idx ← if ix.startsWith "$(" && ix.endsWith ")" then
              let m := ((ix.drop 2).dropEnd 1).toString
              if !macroOk then fail s!"macro index outside a macro line: '{path}'"
              if !isIdent m then fail s!"bad macro argument '{ix}'"
              pure (Idx.macro m)
            else do
              let v ← parseInt ix
              pure (if v < 0 then Idx.fromEnd v.natAbs else Idx.lit v)
          let root ← internRoot s!"{sid} {name}"
          if tl.isEmpty then pure (.elem ⟨root, idx, none⟩)
          else if tl.startsWith "." && isIdent (tl.drop 1).toString then
            pure (.elem ⟨root, idx, some (← internField (tl.drop 1).toString)⟩)
          else fail s!"unsupported storage path '{path}'"
      | _ => fail s!"unsupported storage path '{path}'"

/-! ### SNBT literals: ints, compounds of int fields, lists of those -/

def parseLitElem (s : String) : P Lit := do
  if s.startsWith "{" && s.endsWith "}" then
    let body := ((s.drop 1).dropEnd 1).toString
    if body.isEmpty then return .comp []
    let mut fs : List (Nat × Int) := []
    for kv in body.splitOn "," do
      match kv.splitOn ":" with
      | [k, v] =>
          if !isIdent k then fail s!"bad compound key '{k}'"
          let fid ← internField k
          if fs.any (·.1 == fid) then fail s!"duplicate compound key '{k}'"
          fs := fs ++ [(fid, ← parseInt v)]
      | _ => fail s!"unsupported compound entry '{kv}'"
    return .comp fs
  else
    return .int (← parseInt s)

/-- The literal text, spaces removed (SNBT allows them between tokens; no
    supported literal contains a string). -/
def compact (toks : List String) : P String := do
  for t in toks.dropLast do
    if !(t.endsWith "," || t.endsWith ":" || t.endsWith "[" || t.endsWith "{") then
      fail s!"unsupported space in a literal after '{t}'"
  return String.join toks

def parseLitList (s : String) : P (List Lit) := do
  if !(s.startsWith "[" && s.endsWith "]") then fail s!"expected a list literal, got '{s}'"
  let body := ((s.drop 1).dropEnd 1).toString
  if body.isEmpty then return []
  if body.startsWith "I;" || body.startsWith "B;" || body.startsWith "L;" then
    fail s!"typed arrays are unsupported: '{s}'"
  -- elements never contain ',' inside braces at top level? compounds do:
  -- split at commas outside braces.
  let mut out : List Lit := []
  let mut cur := ""
  let mut depth := 0
  for c in body.toList do
    if c == '{' then depth := depth + 1
    if c == '}' then depth := depth - 1
    if c == ',' && depth == 0 then
      out := out ++ [← parseLitElem cur]; cur := ""
    else cur := cur.push c
  out := out ++ [← parseLitElem cur]
  return out

/-! ### World effects -/

/-- Opaque text with a selector that filters on scores (directly, or through
    a predicate) reads state the effect log does not record. -/
def opaqueText (text : String) : P String := do
  if text.contains '@' && ["scores", "predicate"].any fun w => (text.splitOn w).length > 1 then
    fail "a selector that reads scores is unsupported"
  return text

/-- Score holders read by `{"score":{"name":"X","objective":"vars"}}`
    components of a `tellraw` text. Anything else that reads game state
    (`nbt`, a non-`vars` objective) is rejected. -/
def tellrawReads (text : String) : P (List Nat) := do
  -- Strict JSON only: SNBT text components may leave keys unquoted, use
  -- single quotes, or escape letters, which would hide a `score`/`nbt`.
  let mut inStr := false
  let mut esc := false
  let mut bare := ""
  let mut words : List String := []
  for c in (" ".intercalate ((text.splitOn " ").drop 2)).toList do
    if inStr then
      if esc then
        if !['"', '\\', 'n'].contains c then fail "tellraw: unsupported escape in a string"
        esc := false
      else if c == '\\' then esc := true
      else if c == '"' then inStr := false
    else if c.isAlphanum || c == '_' then bare := bare.push c
    else
      if !bare.isEmpty then words := bare :: words; bare := ""
      if c == '"' then inStr := true
      else if !(" []{},:.-".contains c) then fail s!"tellraw: unsupported character '{c}' (strict JSON only)"
  if !bare.isEmpty then words := bare :: words
  if words.any fun w => !(w == "true" || w == "false" || w.all Char.isDigit) then
    fail "tellraw: only strict JSON text components are supported"
  if (text.splitOn "\"nbt\"").length > 1 then fail "tellraw with an nbt component is unsupported"
  let parts := text.splitOn "{\"score\":{\"name\":\""
  let mut reads := []
  for p in parts.drop 1 do
    match p.splitOn "\",\"objective\":\"vars\"}" with
    | n :: _ :: _ =>
        if n.contains '"' || n.startsWith "@" || n.startsWith "*" then fail "unsupported tellraw score component"
        reads := reads ++ [← intern n]
    | _ => fail "unsupported tellraw score component (only objective vars)"
  if (text.splitOn "\"score\"").length != parts.length then
    fail "unsupported tellraw score component"
  return reads

/-- The command an `execute` chain ends in. -/
def terminal : Cmd → Cmd
  | .exec _ c => terminal c
  | c => c

/-- `Mcf.Sem` models the command's result and success. -/
def hasResult : Cmd → Bool
  | .set .. | .add .. | .remove .. | .get .. | .op .. | .test .. | .sget .. => true
  | _ => false

/-- `data modify` returns 1, or fails when it changes nothing: not
    modelled (on a scalar field it parses to `.set`, whose result is the
    value). `toks`: the command under `store … run` / `return run`. -/
partial def dataWrite (toks : List String) : Bool :=
  match toks with
  | "data" :: m :: _ => m != "get"
  | "execute" :: rest => match rest.dropWhile (· != "run") with
      | _ :: r => dataWrite r
      | [] => false
  | _ => false

def effectHeads : List String := ["setblock", "fill", "summon", "kill"]

mutual
/-- Parse one command from its tokens; must consume all of them. -/
partial def parseCmd (macroOk : Bool) : List String → P Cmd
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
  | "return" :: "run" :: rest => do
      let c ← parseCmd macroOk rest
      match terminal c with
      | .call .. => pure (.retCall c)
      | t =>
          if !hasResult t || dataWrite rest then
            fail "return run <this command> is unsupported (its result is not modelled)"
          pure (.retRun c)
  | ["function", f] => do pure (.call (← fnName f) false [] .nil)
  | ["function", f, "with", "storage", sid, rec] => do
      let g ← fnName f
      -- Macro arguments come from the scalar slots `@sid/rec.<m>`; the
      -- resolver binds them once it knows the callee's macro names. Until
      -- then the record rides in the name (`g|sid/rec`; `g` has no `|`).
      if !(sid.startsWith "mcaml:") || !isLowerIdent (sid.drop 6).toString then
        fail s!"unsupported storage id '{sid}'"
      if !isIdent rec then fail s!"function … with storage: only a whole record is supported, got '{rec}'"
      internRecord s!"{sid} {rec}"
      pure (.call s!"{g}|{sid}/{rec}" false [] .nil)
  | "execute" :: rest => parseExec macroOk [] rest
  | "say" :: rest =>
      if rest.isEmpty then fail "empty say" else do
        pure (.effect (← opaqueText (" ".intercalate ("say" :: rest))) [])
  | toks@("tellraw" :: _) => do
      let t := " ".intercalate toks
      pure (.effect (← opaqueText t) (← tellrawReads t))
  | ["schedule", "function", f, t] => do
      let _ ← fnName f; pure (.effect s!"schedule function {f} {t}" [])
  | ["schedule", "function", f, t, mode] => do
      let _ ← fnName f
      if mode != "append" && mode != "replace" then fail s!"bad schedule mode '{mode}'"
      pure (.effect s!"schedule function {f} {t} {mode}" [])
  | ["data", "get", "storage", sid, path, "1"] => do
      match ← parsePath sid path macroOk with
      | .elem p => pure (.sget p)
      | .scalar k => pure (.get k)
      | .list _ => fail "data get of a whole list is unsupported"
  | "data" :: "modify" :: "storage" :: sid :: path :: mode :: "value" :: litToks => do
      let lit ← compact litToks
      match ← parsePath sid path macroOk, mode with
      | .list r, "set" => pure (.sset r (← parseLitList lit))
      | .list r, "append" => pure (.sappend r (← parseLitElem lit))
      | .scalar k, "set" => pure (.set k (← parseInt lit))
      | _, _ => fail s!"unsupported data modify ({mode} value on '{path}')"
  | ["data", "remove", "storage", sid, path] => do
      match ← parsePath sid path macroOk with
      | .elem ⟨r, ix, none⟩ => pure (.sremove r ix)
      | _ => fail s!"unsupported data remove on '{path}' (only list elements)"
  | toks@(h :: _) =>
      if effectHeads.contains h then
        let t := " ".intercalate toks
        -- A sign or a text display resolves its text's `score` and `nbt`
        -- components when it is placed.
        if t.contains '$' || t.contains '\\' ||
            ["score", "nbt", "storage"].any (fun w => (t.splitOn w).length > 1) then
          fail s!"unsupported command: {t}"
        else do pure (.effect (← opaqueText t) [])
      else fail s!"unsupported command: {" ".intercalate toks}"
  | [] => fail "empty command"

partial def fnName (f : String) : P String :=
  if f.startsWith "mcaml:" && isLowerIdent (f.drop 6).toString then pure (f.drop 6).toString
  else fail s!"unsupported function '{f}'"

/-- Accumulate `execute` subcommands until `run` or end of line. -/
partial def parseExec (macroOk : Bool) (acc : List Sub) : List String → P Cmd
  | [] =>
      -- Without `run`, the chain must END in a condition (it is the
      -- executable); `execute store …` alone is an incomplete command.
      match acc with
      | .cond .. :: _ => pure (.test acc.reverse)
      | _ => fail "execute without run must end in an if/unless condition"
  | "run" :: rest => do
      let c ← parseCmd macroOk rest
      let stores := acc.any (fun | .storeResult _ | .storeSuccess _ | .storeElem .. => true | _ => false)
      if stores then
        if !hasResult (terminal c) || dataWrite rest then
          fail "execute store … run <this command> is unsupported (its result is not modelled)"
      pure (.exec acc.reverse c)
  | "store" :: mode :: "score" :: n :: o :: rest => do
      let k ← holder n o
      match mode with
      | "result" => parseExec macroOk (.storeResult k :: acc) rest
      | "success" => parseExec macroOk (.storeSuccess k :: acc) rest
      | m => fail s!"unknown store mode '{m}'"
  | "store" :: mode :: "storage" :: sid :: path :: "int" :: "1" :: rest => do
      let res ← match mode with
        | "result" => pure true
        | "success" => pure false
        | m => fail s!"unknown store mode '{m}'"
      match ← parsePath sid path macroOk with
      | .elem p => parseExec macroOk (.storeElem res p :: acc) rest
      | .scalar k =>
          parseExec macroOk ((if res then Sub.storeResult k else Sub.storeSuccess k) :: acc) rest
      | .list _ => fail "store into a whole list is unsupported"
  | pol :: "data" :: "storage" :: sid :: path :: rest => do
      let p ← polarity pol
      let c ← match ← parsePath sid path macroOk with
        | .elem ep => pure (Cond.data ep)
        | .list r => pure (Cond.exists r)
        | .scalar k => pure (Cond.matches k none none)  -- true iff it is set
      parseExec macroOk (.cond p c :: acc) rest
  | pol :: "score" :: a :: o1 :: "matches" :: r :: rest => do
      let p ← polarity pol
      let k ← holder a o1
      let (lo, hi) ← parseRange r
      parseExec macroOk (.cond p (.matches k lo hi) :: acc) rest
  | pol :: "score" :: a :: o1 :: c :: b :: o2 :: rest => do
      let p ← polarity pol
      match parseCmp c with
      | some cmp =>
          let ka ← holder a o1; let kb ← holder b o2
          parseExec macroOk (.cond p (.cmp ka cmp kb) :: acc) rest
      | none => fail s!"unknown comparison '{c}'"
  | toks => fail s!"unsupported execute subcommand: {" ".intercalate toks}"

partial def polarity : String → P Bool
  | "if" => pure true
  | "unless" => pure false
  | s => fail s!"expected if/unless, got '{s}'"
end

/-- A line is a command unless blank or a `#` comment. A macro line (`$…`)
    must contain a `$(…)` (vanilla rejects the file otherwise); its macro
    arguments may only appear as list indices. Returns the commands and
    whether the file is a macro function. -/
def parseFile (text : String) : P (List Cmd × Bool) := do
  let mut out := #[]
  let mut isMacro := false
  -- Java's line reader also ends a line at a lone carriage return: it would
  -- hide a command in a comment or a message.
  if (text.splitOn "\r").tail.any fun t => !t.isEmpty && !t.startsWith "\n" then
    fail "a carriage return inside a line is unsupported"
  for raw in text.splitOn "\n" do
    let l := raw.trimAscii.toString
    -- Vanilla joins such a line (even a comment) with the next one.
    if l.endsWith "\\" then fail s!"line continuation is unsupported: {l}"
    if l.isEmpty || l.startsWith "#" then continue
    let (body, m) := if l.startsWith "$" then ((l.drop 1).toString, true) else (l, false)
    if m then
      if !((body.splitOn "$(").length > 1) then fail s!"macro line without a macro argument: {l}"
      isMacro := true
      -- Macro arguments may only be list indices of commands the model
      -- interprets: in a score name or a message they are read per call.
      let isText := fun (t : String) => t == "say" || t == "tellraw" || t == "schedule" ||
        effectHeads.contains t
      if ((body.splitOn " ").dropWhile (!isText ·)).any fun t => (t.splitOn "$(").length > 1 then
        fail s!"macro argument in opaque text is unsupported: {l}"
      for part in (body.splitOn "$(").dropLast do
        if !part.endsWith "[" then fail s!"macro argument outside a list index: {l}"
    -- Exactly one space separates arguments: an empty token matches no
    -- command form (messages keep theirs).
    let toks := body.splitOn " "
    match (parseCmd m toks).run (← get) with
    | .ok (c, t) => set t; out := out.push c
    | .error e => fail s!"{e}\n  in line: {l}"
  return (out.toList, isMacro)

def lookup (files : List (String × String)) (f : String) : P String :=
  match files.find? (·.1 == f) with
  | some (_, t) => pure t
  | none => fail s!"no file for function mcaml:{f}"

/-! ### Resolution -/

/-- Macro names used as indices in a command. -/
def macroIdxs : Cmd → List String
  | .exec subs c => (subs.flatMap fun
      | .storeElem _ ⟨_, .macro m, _⟩ | .cond _ (.data ⟨_, .macro m, _⟩) => [m]
      | _ => []) ++ macroIdxs c
  | .test subs => subs.flatMap fun
      | .storeElem _ ⟨_, .macro m, _⟩ | .cond _ (.data ⟨_, .macro m, _⟩) => [m]
      | _ => []
  | .retRun c | .retCall c => macroIdxs c
  | .sget ⟨_, .macro m, _⟩ => [m]
  | .sremove _ (.macro m) => [m]
  | _ => []

def substIdx (env : List (String × Nat)) : Idx → Idx
  | .macro m => match env.find? (·.1 == m) with
    | some (_, k) => .slot k
    | none => .macro m
  | i => i

def substPath (env : List (String × Nat)) (p : EPath) : EPath := { p with idx := substIdx env p.idx }

def substSub (env : List (String × Nat)) : Sub → Sub
  | .storeElem r p => .storeElem r (substPath env p)
  | .cond b (.data p) => .cond b (.data (substPath env p))
  | s => s

/-- Substitute macro indices in one (unresolved) command. -/
def substCmd (env : List (String × Nat)) : Cmd → Cmd
  | .exec subs c => .exec (subs.map (substSub env)) (substCmd env c)
  | .test subs => .test (subs.map (substSub env))
  | .retRun c => .retRun (substCmd env c)
  | .retCall c => .retCall (substCmd env c)
  | .sget p => .sget (substPath env p)
  | .sremove r ix => .sremove r (substIdx env ix)
  | c => c

/-- Function names after `function` tokens (not `schedule function`,
    which is an effect, not a call). -/
def callTargets : List String → List String
  | prev :: "function" :: t :: rest =>
      let more := callTargets (t :: rest)
      if prev != "schedule" && t.startsWith "mcaml:" then (t.drop 6).toString :: more else more
  | "function" :: t :: rest =>
      let more := callTargets (t :: rest)
      if t.startsWith "mcaml:" then (t.drop 6).toString :: more else more
  | _ :: rest => callTargets rest
  | [] => []

/-- The functions `g`'s file calls (a textual scan; no file: none). Used
    only to decide which calls are oracle calls: any answer is sound. -/
def calleesOf (files : List (String × String)) (g : String) : List String :=
  match files.find? (·.1 == g) with
  | none => []
  | some (_, text) =>
      (text.splitOn "\n" |>.flatMap fun l =>
        callTargets ((l.splitOn " ").filter (· ≠ ""))).eraseDups

/-- Every function reachable from `todo` (one or more calls away). -/
partial def reachable (files : List (String × String)) (todo seen : List String) :
    List String :=
  match todo with
  | [] => seen
  | g :: rest =>
      if seen.contains g then reachable files rest seen
      else reachable files (calleesOf files g ++ rest) (g :: seen)

/-- `g` is on a call-graph cycle (it can reach itself). -/
def onCycle (files : List (String × String)) (g : String) : Bool :=
  (reachable files (calleesOf files g) []).contains g

/-- Inline every call, except calls to functions on a call-graph cycle
    (`isRec`), which become oracle calls `rcall`. `stack` = functions being
    expanded (a cycle the `isRec` test missed is still rejected). -/
partial def resolveCmd (files : List (String × String)) (isRec : String → Bool)
    (stack : List String) (tail : Bool := false) : Cmd → P Cmd
  | .call name _ _ _ => do
      let (g, args) := match name.splitOn "|" with
        | [g, rec] => (g, some rec)
        | _ => (name, none)
      if stack.contains g && !isRec g then
        fail s!"recursive call to mcaml:{g} (calls are inlined)"
      let (cmds, isMacro) ← parseFile (← lookup files g)
      match args, isMacro with
      | none, true => fail s!"macro function mcaml:{g} called without arguments"
      | none, false =>
          if isRec g then return .rcall g tail []
          let body ← cmds.mapM (resolveCmd files isRec (g :: stack) false)
          pure (.call g tail [] (Cmds.ofList body))
      | some rec, _ =>
          -- `rec` = "<sid>/<record>"; snapshot each macro argument into a
          -- hidden slot named after the CALLEE (not the call site): `g`'s
          -- body cannot call `g` again unless `g` is an oracle call (whose
          -- body is checked on its own), so one slot per callee argument
          -- suffices, and two programs calling the same macro function
          -- share it, which keeps their states comparable.
          let names := (cmds.flatMap macroIdxs).eraseDups
          let mut env : List (String × Nat) := []
          let mut binds : List (Nat × Nat) := []
          for m in names do
            let h ← intern s!"$macro:{g}.{m}"
            let src ← intern s!"@{rec}.{m}"
            env := env ++ [(m, h)]
            binds := binds ++ [(h, src)]
          if isRec g then return .rcall g tail binds
          let body ← (cmds.map (substCmd env)).mapM (resolveCmd files isRec (g :: stack) false)
          pure (.call g tail binds (Cmds.ofList body))
  | .exec subs c => do pure (.exec subs (← resolveCmd files isRec stack tail c))
  | .retRun c => do pure (.retRun (← resolveCmd files isRec stack false c))
  | .retCall c => do pure (.retCall (← resolveCmd files isRec stack true c))
  | c => pure c

/-- Resolve an entry point. A macro function is checked as if called with
    `function mcaml:<f> with storage mcaml:tmp args` (MCaml's only macro
    calling convention): its macro arguments are the symbolic slots
    `@mcaml:tmp/args.<m>`. -/
def resolveFn (files : List (String × String)) (isRec : String → Bool) (f : String) :
    P Cmds := do
  let (_, isMacro) ← parseFile (← lookup files f)
  let name := if isMacro then s!"{f}|mcaml:tmp/args" else f
  internRecord "mcaml:tmp args"
  match ← resolveCmd files isRec [] true (.call name false [] .nil) with
  | .call _ _ [] body => return body
  | c => return .cons (.retCall c) .nil

/-- The body of a recursive function `g`, as its oracle calls run it: macro
    arguments read from the hidden slots the caller bound (`resolveCmd`). -/
def resolveBody (files : List (String × String)) (isRec : String → Bool) (g : String) :
    P Cmds := do
  let (cmds, isMacro) ← parseFile (← lookup files g)
  let mut env : List (String × Nat) := []
  if isMacro then
    for m in (cmds.flatMap macroIdxs).eraseDups do
      env := env ++ [(m, ← intern s!"$macro:{g}.{m}")]
  let body ← (cmds.map (substCmd env)).mapM (resolveCmd files isRec [g] false)
  return Cmds.ofList body

/-- Names of the oracle calls in a resolved program (inlined bodies
    included). -/
partial def rcallNames (cs : Cmds) : List String :=
  cs.toList.flatMap go
where
  go : Cmd → List String
    | .rcall g _ _ => [g]
    | .call _ _ _ b => rcallNames b
    | .exec _ c | .retRun c | .retCall c => go c
    | _ => []

/-- Resolve the bodies of every recursive function reachable from `todo`
    (`done` = already resolved), reference and candidate side by side. -/
partial def resolveBodies (refFiles candFiles : List (String × String))
    (isRec : String → Bool) (todo : List String) (done : List (String × Cmds × Cmds)) :
    P (List (String × Cmds × Cmds)) := do
  match todo with
  | [] => return done.reverse
  | g :: rest =>
      if done.any (·.1 == g) then return ← resolveBodies refFiles candFiles isRec rest done
      -- A function only one side has: the other cannot call it (`resolveCmd`
      -- looks every callee up), so its body there does not matter.
      let one := fun (files : List (String × String)) =>
        if files.any (·.1 == g) then resolveBody files isRec g else pure .nil
      let r ← one refFiles
      let c ← one candFiles
      resolveBodies refFiles candFiles isRec (rest ++ rcallNames r ++ rcallNames c)
        ((g, r, c) :: done)

/-- `g` has the same file text on both sides. -/
def sameFile (refFiles candFiles : List (String × String)) (g : String) : Bool :=
  match refFiles.find? (·.1 == g), candFiles.find? (·.1 == g) with
  | some (_, a), some (_, b) => a == b
  | _, _ => false

/-- Functions a resolved program schedules (its `schedule` effect texts). -/
partial def scheduledNames (cs : Cmds) : List String :=
  cs.toList.flatMap go
where
  go : Cmd → List String
    | .effect t _ => match t.splitOn " " with
        | "schedule" :: "function" :: f :: _ => [(f.drop 6).toString]
        | _ => []
    | .call _ _ _ b => scheduledNames b
    | .exec _ c | .retRun c | .retCall c => go c
    | _ => []

/-- Every function `todo` reaches, through calls or `schedule`. -/
partial def reachAll (files : List (String × String)) (todo seen : List String) : List String :=
  match todo with
  | [] => seen
  | g :: rest =>
      if seen.contains g then reachAll files rest seen
      else
        let next := match files.find? (·.1 == g) with
          | none => []
          | some (_, text) => ((text.splitOn "function mcaml:").drop 1).map fun p =>
              (p.takeWhile isIdentChar).toString
        reachAll files (next ++ rest) (g :: seen)

/-- `<f>_call<N>`: a save/restore helper around one call. -/
def isHelper (g : String) : Bool :=
  match g.splitOn "_call" with
  | _ :: tl@(_ :: _) => let d := tl.getLast!; !d.isEmpty && d.all Char.isDigit
  | _ => false

/-! ### Which scores are set

The semantics gives every slot a value, so `scoreboard players add X vars 0`
would be a no-op. In the game it creates an unset `X` as 0, and a later
`execute if score X vars …` then no longer fails. For each score a program
may leave set or unset, the resolved programs therefore carry a ghost slot
`@set/isset.<X>` that is set to 1 wherever `X` is written or created. It is an
ordinary slot that both sides must leave equal, at the end and at every
oracle call, for every entry value (0 = unset).

No ghost is needed for a score nobody reads (a `set` on one side only changes
its value, for some entry value), nor for the compiler's own slots
(`alwaysSet`), which compiled code sets before it reads them.

Lists likewise: a missing list acts like an empty one except in
`if data storage <list>`, and `append` creates it. A list that is created or
tested has a ghost `@set/islist.<L>`, and the test reads the ghost
(`Cond.exists` is constantly true otherwise). A missing list is then the
entry state "ghost 0, length 0", which the theorem covers. Only the
compiler's own lists (`ownList`) need no ghost, unless a program tests them. -/

/-- Slots of the runtime's list walkers and array helpers, each set by the
    helper that starts them (`codegen_helpers.ml`). -/
def helperSlots : List String :=
  ["$wr_h", "$wr_cache_h", "$wr_prev", "$wr_tmp_h", "$arr_len", "$arr_bit", "$arr_two"]

/-- Slots compiled code never reads unset (`$r<N>` and other scratch slots
    included). A convention, not checked: a hand-written `cmd!` that creates
    a score with such a name (`add $ref_x_1 vars 0`) is outside the contract.
    Without it no rewrite could drop a read of a `$ref_` constant, since
    `operation $r0 = $ref_licm_0` would count as creating it. -/
def alwaysSet (n : String) : Bool :=
  n == retName || helperSlots.contains n || (n.startsWith "$r" && n.length > 2 && (n.drop 2).all Char.isDigit) ||
  ["$ret", "$arr_result", "$arr_set_val", "$fmul_t", "$code", "$arr_idx", "$objpool_next",
    "$scratch_next", "$c256"].contains n ||
  ["param_", "$ref_", "$region_save_", "$apply_arg_", "$macro:", "@mcaml:tmp/"].any
    fun (p : String) => n.startsWith p

def ghostName (n : String) : String := "@set/isset." ++ n

/-- Lists the compiler's runtime creates itself. -/
def ownList (n : String) : Bool := n.startsWith "mcaml:stk " || n.startsWith "mcaml:tmp "

def listGhostName (n : String) : String := "@set/islist." ++ n.replace " " "/"

def subStores : List Sub → List Nat := List.filterMap fun
  | .storeResult k | .storeSuccess k => some k
  | _ => none

def subConds : List Sub → List Sub := List.filter fun
  | .cond .. => true
  | _ => false

/-- The conditions inside `c` that decide whether an enclosing `store`
    stores (`Mcf.step`: `fired`). -/
def fireConds : Cmd → List Sub
  | .exec subs c => subConds subs ++ fireConds c
  | .test subs => (subConds subs).dropLast
  | .retRun c | .retCall c => fireConds c
  | _ => []

/-- `(conditions, slot)`: `c` writes or creates `slot` if they hold (inlined
    callees apart). -/
def createdBy : Cmd → List (List Sub × Nat)
  | .set k _ | .add k _ | .remove k _ => [([], k)]
  | .op d _ k => [([], d), ([], k)]
  | .exec subs c =>
      (createdBy c).map (fun x => (subConds subs ++ x.1, x.2)) ++
      (subStores subs).map fun k => (subConds subs ++ fireConds c, k)
  | .test subs => (subStores subs).map fun k => ((subConds subs).dropLast, k)
  | .retRun c | .retCall c => createdBy c
  | _ => []

/-- The same for lists. -/
def listsBy : Cmd → List (List Sub × Nat)
  | .sset r _ | .sappend r _ => [([], r)]
  | .exec subs c => (listsBy c).map fun x => (subConds subs ++ x.1, x.2)
  | .retRun c | .retCall c => listsBy c
  | _ => []

/-- Lists a program creates, and lists whose existence it tests. -/
partial def listsIn (cs : Cmds) : List Nat × List Nat :=
  cs.toList.foldl (fun x c => let y := go c; (x.1 ++ y.1, x.2 ++ y.2)) ([], [])
where
  tests (subs : List Sub) : List Nat := subs.filterMap fun
    | .cond _ (.exists r) => some r
    | _ => none
  go : Cmd → List Nat × List Nat
    | .sset r _ | .sappend r _ => ([r], [])
    | .exec subs c => let y := go c; (y.1, tests subs ++ y.2)
    | .test subs => ([], tests subs)
    | .retRun c | .retCall c => go c
    | .call _ _ _ b => listsIn b
    | _ => ([], [])

partial def createdIn (cs : Cmds) : List Nat := cs.toList.flatMap fun c =>
  (createdBy c).map (·.2) ++ inner c
where
  inner : Cmd → List Nat
    | .call _ _ _ b => createdIn b
    | .exec _ c | .retRun c | .retCall c => inner c
    | _ => []

/-- Slots a program reads in any way. -/
partial def readIn (cs : Cmds) : List Nat := cs.toList.flatMap go
where
  idx : Idx → List Nat
    | .slot k => [k]
    | _ => []
  sub : Sub → List Nat
    | .cond _ (.matches k _ _) => [k]
    | .cond _ (.cmp a _ b) => [a, b]
    | .cond _ (.data p) | .storeElem _ p => idx p.idx
    | .cond _ (.exists _) | .storeResult _ | .storeSuccess _ => []
  go : Cmd → List Nat
    | .add k _ | .remove k _ | .get k => [k]
    | .op d _ k => [d, k]
    | .exec subs c => subs.flatMap sub ++ go c
    | .test subs => subs.flatMap sub
    | .retRun c | .retCall c => go c
    | .call _ _ binds b => binds.map (·.2) ++ readIn b
    | .rcall _ _ binds => binds.map (·.2)
    | .sget p => idx p.idx
    | .sremove _ i => idx i
    | .effect _ rs => rs
    | .set .. | .ret _ | .sset .. | .sappend .. => []

/-- The ghosts of a finished table: of scores, and of lists. -/
def ghostIn (t : Tab) (k : Nat) : Option Nat :=
  (t.slots[k]?).bind fun n => t.slots.findIdx? (· == ghostName n)

def listGhostIn (t : Tab) (r : Nat) : Option Nat :=
  (t.roots[r]?).bind fun n => t.slots.findIdx? (· == listGhostName n)

/-- Holds a list's ghost while a command that tests the list and creates it
    runs (`unless data storage L run data modify storage L set value []`).
    Named like a macro argument: scratch, and nobody else's. -/
def wasName : String := "$macro:@was"

/-- `(slot, lo, hi)`: the range tests on scores in `c`'s conditions. -/
def rangeTests : Cmd → List (Nat × Option Int × Option Int)
  | .exec subs c => go subs ++ rangeTests c
  | .test subs => go subs
  | .retRun c | .retCall c => rangeTests c
  | _ => []
where
  go (subs : List Sub) := subs.filterMap fun
    | .cond _ (.matches k lo hi) => if lo.isNone && hi.isNone then none else some (k, lo, hi)
    | _ => none

/-- Set the ghosts before each command that creates their scores or lists,
    under the command's own conditions, and let existence tests read them.
    A score that lies in a range it is tested for is set (`Scan` accepts a
    test of a score that may be unset only if the unset score acts like a
    value outside every tested range), so its ghost is set there too: that
    changes nothing in a real state, and rules out unreal ones.
    No command reads the ghost of a score. One that tests the list it creates
    must see the ghost from before, so it tests a copy (`wasName`). -/
partial def markSet (t : Tab) (cs : Cmds) : Cmds :=
  .ofList (cs.toList.flatMap fun c => mark (inner c))
where
  sub : Sub → Sub
    | .cond p (.exists r) => match listGhostIn t r with
        | some g => .cond p (.matches g (some 1) none)
        | none => .cond p (.exists r)
    | s => s
  redirect (g h : Nat) : Cmd → Cmd
    | .exec subs c => .exec (subs.map fun
        | .cond p (.matches k lo hi) => .cond p (.matches (if k == g then h else k) lo hi)
        | s => s) (redirect g h c)
    | .retRun c => .retRun (redirect g h c)
    | .retCall c => .retCall (redirect g h c)
    | c => c
  setIf (conds : List Sub) (g : Nat) : Cmd :=
    if conds.isEmpty then .set g 1 else .exec conds (.set g 1)
  tests (g : Nat) (conds : List Sub) : Bool := conds.any fun
    | .cond _ (.matches k _ _) => k == g
    | _ => false
  mark (c : Cmd) : List Cmd :=
    let scores := (((createdBy c).filterMap fun (conds, k) =>
      (ghostIn t k).map fun g => setIf conds g) ++
      ((rangeTests c).filterMap fun (k, lo, hi) =>
        (ghostIn t k).map fun g => setIf [.cond true (.matches k lo hi)] g)).eraseDups
    -- (A command creates at most one list.)
    match (listsBy c).filterMap fun (conds, r) => (listGhostIn t r).map (conds, ·) with
    | (conds, g) :: _ =>
        match tests g conds, t.slots.findIdx? (· == wasName) with
        | true, some h => scores ++ [.op h .assign g, setIf conds g, redirect g h c]
        | _, _ => scores ++ [setIf conds g, c]
    | [] => scores ++ [c]
  inner : Cmd → Cmd
    | .call g tail binds b => .call g tail binds (markSet t b)
    | .exec subs c => .exec (subs.map sub) (inner c)
    | .test subs => .test (subs.map sub)
    | .retRun c => .retRun (inner c)
    | .retCall c => .retCall (inner c)
    | c => c

/-- Give every score and list that needs one its ghost, in both programs and
    all bodies. -/
def addGhosts (x : Cmds × Cmds × Bodies) : P (Cmds × Cmds × Bodies) := do
  let (r, c, bs) := x
  let all := r :: c :: bs.flatMap fun (_, a, b) => [a, b]
  let reads := all.flatMap readIn
  let t ← get
  for k in (all.flatMap createdIn).eraseDups do
    if reads.contains k && !alwaysSet t.slots[k]! then
      discard (intern (ghostName t.slots[k]!))
  let made := (all.flatMap fun p => (listsIn p).1).filter fun r => !ownList t.roots[r]!
  for r in (made ++ all.flatMap fun p => (listsIn p).2).eraseDups do
    discard (intern (listGhostName t.roots[r]!))
    discard (intern wasName)
  let t ← get
  return (markSet t r, markSet t c, bs.map fun (g, a, b) => (g, markSet t a, markSet t b))

/-- Resolve the reference and the candidate entry points against one shared
    table (reference first, so its ids are stable), plus the bodies of every
    function called as an oracle: (name, reference body, candidate body).
    A function is an oracle call if it is on a cycle on either side or, when
    `modular`, if it is not the entry point and its file is the same on both
    sides (a modular check: its body is then proved equal to itself, by
    `rfl` when its callees are opaque too, instead of being inlined into
    every caller). With `helpers`, a save/restore helper on a cycle is inlined
    all the same (the function it calls back is the oracle call), so its
    caller's proof sees what it saves. Either way the soundness theorem is the same
    (`Verified.sound`): an oracle call means "run the callee's body".
    `ghosts` is off only for running one side (`resolveOne`). -/
def resolvePair (modular helpers : Bool) (refFiles candFiles : List (String × String)) (f : String)
    (ghosts : Bool := true) :
    Except String (Cmds × Cmds × Tab × List (String × Cmds × Cmds)) :=
  let cyc := fun g => onCycle refFiles g || onCycle candFiles g
  let isRec := fun g => if helpers && isHelper g && cyc g then false else cyc g ||
    (modular && g != f && sameFile refFiles candFiles g)
  match (do
      -- The result slot first: `Mcf.Sem` fixes its id (0).
      let _ ← intern retName
      let r ← resolveFn refFiles isRec f
      let c ← resolveFn candFiles isRec f
      let bs ← resolveBodies refFiles candFiles isRec (rcallNames r ++ rcallNames c) []
      -- A scheduled function runs later, outside this check, so it (and all
      -- it reaches) must be the same on both sides.
      let sched := (r :: c :: bs.flatMap fun (b : String × Cmds × Cmds) => [b.2.1, b.2.2]).flatMap scheduledNames
      for g in reachAll refFiles sched [] do
        if !sameFile refFiles candFiles g then
          fail s!"schedules a function that reaches mcaml:{g}, which is missing or differs between the two sides"
      if ghosts then addGhosts (r, c, bs) else pure (r, c, bs)).run {} with
  | .ok ((r, c, bs), t) => .ok (r, c, t, bs)
  | .error e => .error e

/-! ### Hints for the proof (not trusted, see `Mcf.Plan`)

Comment lines of a candidate's files say how its functions correspond to
the reference's:

  `#! like <g>`                 this function stands for the reference's `g`
  `#! given if score … …`       and is only entered when this holds
  `#! unroll <g> <k>`           compare after unrolling `g`'s calls `k` times
  `#! decreases <score>`        (closed forms) why `g` ends: every call it
                                makes of itself has a smaller <score>

and `<g>.sum` (same lines, then commands without calls) is a closed form of
the reference's `g`. Lines `given` are the conditions of an `execute`. -/

structure Hint where
  like : Option String := none
  given : List (Bool × Cond) := []
  unroll : Option (String × Nat) := none
  rank : Option Nat := none
  deriving Repr, Inhabited

def parseHint (text : String) : P Hint := do
  let mut h : Hint := {}
  for raw in text.splitOn "\n" do
    let l := raw.trimAscii.toString
    unless l.startsWith "#! " do continue
    match (l.splitOn " ").tail with
    | ["like", g] => h := { h with like := some g }
    | ["unroll", g, k] =>
        let some k := k.toNat? | fail s!"bad hint: {l}"
        h := { h with unroll := some (g, k) }
    | ["decreases", x] => h := { h with rank := some (← holder x "vars") }
    | "given" :: rest =>
        match ← parseCmd false ("execute" :: rest) with
        | .test subs => h := { h with given := h.given ++ condsOf subs }
        | _ => fail s!"bad hint: {l}"
    | _ => fail s!"unknown hint: {l}"
  return h

/-- Hints of the files `files` for `bodies`, and the closed forms `sums`,
    over the finished table `t`: they may name nothing new. -/
def resolveHints (t : Tab) (files sums : List (String × String)) (fns : List String) :
    Except String (List (String × Hint) × List (String × Hint × Cmds)) := do
  let act : P (List (String × Hint) × List (String × Hint × Cmds)) := do
    let hs ← fns.filterMapM fun f => match files.find? (·.1 == f) with
      | some (_, text) => return some (f, ← parseHint text)
      | none => return none
    let ss ← sums.mapM fun (g, text) => do
      let h ← parseHint text
      let (cmds, _) ← parseFile text
      return (g, h, markSet t (Cmds.ofList cmds))
    return (hs, ss)
  let (r, t') ← act.run t
  if t' != t then
    throw s!"a hint names a score or storage that neither side uses: {(t'.slots.toList.drop t.slots.size)}"
  return r

/-- One side alone (concrete evaluation): the entry body, the table, and
    the recursive functions' bodies. -/
def resolveOne (files : List (String × String)) (f : String) :
    Except String (Cmds × Tab × List (String × Cmds)) :=
  match resolvePair false false files files f (ghosts := false) with
  | .ok (r, _, t, bs) => .ok (r, t, bs.map fun (g, b, _) => (g, b))
  | .error e => .error e

end Mcf.Parse
