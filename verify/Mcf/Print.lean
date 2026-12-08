import Mcf.Syntax

/-! Print ASTs as Lean source for the generated proof files. Soundness does
not depend on this printer: the generated file re-checks with `native_decide`
that parsing the embedded file texts yields exactly the printed AST. -/
namespace Mcf.Print

def int (v : Int) : String := if v < 0 then s!"({v})" else s!"{v}"

def optInt : Option Int → String
  | none => "none"
  | some v => s!"(some {int v})"

def bool (b : Bool) : String := if b then "true" else "false"

def op : Op → String
  | .assign => ".assign" | .add => ".add" | .sub => ".sub" | .mul => ".mul"
  | .div => ".div" | .mod => ".mod" | .min => ".min" | .max => ".max"
  | .swap => ".swap"

def cmp : Cmp → String
  | .eq => ".eq" | .lt => ".lt" | .le => ".le" | .gt => ".gt" | .ge => ".ge"

def cond : Cond → String
  | .matches k lo hi => s!"(.matches {k} {optInt lo} {optInt hi})"
  | .cmp a c b => s!"(.cmp {a} {cmp c} {b})"

def sub : Sub → String
  | .cond p c => s!".cond {bool p} {cond c}"
  | .storeResult k => s!".storeResult {k}"
  | .storeSuccess k => s!".storeSuccess {k}"

def list (xs : List String) : String := "[" ++ ", ".intercalate xs ++ "]"

mutual
partial def cmd : Cmd → String
  | .set k v => s!"(.set {k} {int v})"
  | .add k v => s!"(.add {k} {int v})"
  | .remove k v => s!"(.remove {k} {int v})"
  | .get k => s!"(.get {k})"
  | .op d o k => s!"(.op {d} {op o} {k})"
  | .exec subs none => s!"(.exec {list (subs.map sub)} none)"
  | .exec subs (some c) => s!"(.exec {list (subs.map sub)} (some {cmd c}))"
  | .ret v => s!"(.ret {int v})"
  | .retRun c => s!"(.retRun {cmd c})"
  | .call n b => s!"(.call {n.quote} {cmds b})"
  | .effect t => s!"(.effect {t.quote})"

partial def cmds (cs : List Cmd) : String :=
  "[\n    " ++ ",\n    ".intercalate (cs.map cmd) ++ "]"
end

/-- Names of every function a resolved body calls (transitively). -/
partial def calledNames : List Cmd → List String
  | [] => []
  | c :: cs => (go c) ++ calledNames cs
where
  go : Cmd → List String
    | .call n b => n :: calledNames b
    | .exec _ (some c) => go c
    | .retRun c => go c
    | _ => []

/-- Effect texts in program order, callee bodies flattened. Stage 1 only
    accepts candidates whose sequence equals the reference's. -/
partial def effectTexts : List Cmd → List String
  | [] => []
  | c :: cs => go c ++ effectTexts cs
where
  go : Cmd → List String
    | .effect t => [t]
    | .call _ b => effectTexts b
    | .exec _ (some c) => go c
    | .retRun c => go c
    | _ => []

end Mcf.Print
