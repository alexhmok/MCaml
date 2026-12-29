import Mcf.Syntax

/-! Print ASTs as Lean source for the generated proof files. Soundness does
not depend on this printer: the generated file re-checks with `native_decide`
that parsing the embedded file texts yields exactly the printed AST. -/
namespace Mcf.Print

def int (v : Int) : String := if v < 0 then s!"({v})" else s!"{v}"

def optInt : Option Int → String
  | none => "none"
  | some v => s!"(some {int v})"

def optNat : Option Nat → String
  | none => "none"
  | some v => s!"(some {v})"

def bool (b : Bool) : String := if b then "true" else "false"

def list (xs : List String) : String := "[" ++ ", ".intercalate xs ++ "]"

def op : Op → String
  | .assign => ".assign" | .add => ".add" | .sub => ".sub" | .mul => ".mul"
  | .div => ".div" | .mod => ".mod" | .min => ".min" | .max => ".max"
  | .swap => ".swap"

def cmp : Cmp → String
  | .eq => ".eq" | .lt => ".lt" | .le => ".le" | .gt => ".gt" | .ge => ".ge"

def idx : Idx → String
  | .lit v => s!"(.lit {int v})"
  | .fromEnd n => s!"(.fromEnd {n})"
  | .slot k => s!"(.slot {k})"
  | .macro m => s!"(.macro {m.quote})"

def epath (p : EPath) : String := s!"⟨{p.root}, {idx p.idx}, {optNat p.field}⟩"

def lit : Lit → String
  | .int v => s!"(.int {int v})"
  | .comp fs => s!"(.comp {list (fs.map fun (k, v) => s!"({k}, {int v})")})"

def cond : Cond → String
  | .matches k lo hi => s!"(.matches {k} {optInt lo} {optInt hi})"
  | .cmp a c b => s!"(.cmp {a} {cmp c} {b})"
  | .data p => s!"(.data {epath p})"
  | .exists r => s!"(.exists {r})"

def pre (cs : List (Bool × Cond)) : String := list (cs.map fun (b, c) => s!"({bool b}, {cond c})")

def sub : Sub → String
  | .cond p c => s!".cond {bool p} {cond c}"
  | .storeResult k => s!".storeResult {k}"
  | .storeSuccess k => s!".storeSuccess {k}"
  | .storeElem r p => s!".storeElem {bool r} {epath p}"

/-- Print a command; call bodies are referenced by name (`bodyName`),
    see `chain`. -/
def cmdWith (bodyName : Cmds → String) : Cmd → String
  | .set k v => s!"(.set {k} {int v})"
  | .add k v => s!"(.add {k} {int v})"
  | .remove k v => s!"(.remove {k} {int v})"
  | .get k => s!"(.get {k})"
  | .op d o k => s!"(.op {d} {op o} {k})"
  | .exec subs c => s!"(.exec {list (subs.map sub)} {cmdWith bodyName c})"
  | .test subs => s!"(.test {list (subs.map sub)})"
  | .ret v => s!"(.ret {int v})"
  | .retRun c => s!"(.retRun {cmdWith bodyName c})"
  | .retCall c => s!"(.retCall {cmdWith bodyName c})"
  | .call n tl bs b =>
      s!"(.call {n.quote} {bool tl} {list (bs.map fun (h, a) => s!"({h}, {a})")} {bodyName b})"
  | .rcall n tl bs => s!"(.rcall {n.quote} {bool tl} {list (bs.map fun (h, a) => s!"({h}, {a})")})"
  | .sget p => s!"(.sget {epath p})"
  | .sset r ls => s!"(.sset {r} {list (ls.map lit)})"
  | .sappend r l => s!"(.sappend {r} {lit l})"
  | .sremove r i => s!"(.sremove {r} {idx i})"
  | .effect t rs => s!"(.effect {t.quote} {rs})"

/-- Call bodies nested in a command, outermost first. -/
def bodiesOf : Cmd → List Cmds
  | .exec _ c | .retRun c | .retCall c => bodiesOf c
  | .call _ _ _ b => [b]
  | _ => []

/-- Print `cs` as a chain of definitions `<name>_<i> : Cmds := .cons c_i
    <name>_<i+1>` (and every call body as its own chain), so the symbolic
    executor unfolds ONE command at a time: the rest of the program stays
    behind a constant that `simp` does not traverse. Returns the definitions
    in dependency order; `<name>_0` is the head. -/
partial def chain (name : String) (cs : Cmds) : List String := Id.run do
  let cmds := cs.toList
  let mut defs : List String := []
  let mut out : List String := [s!"def {name}_{cmds.length} : Cmds := .nil"]
  for i in (List.range cmds.length).reverse do
    let c := cmds[i]!
    let bodies := bodiesOf c
    let mut names : List (Cmds × String) := []
    for (b, j) in bodies.zipIdx do
      let bn := s!"{name}_{i}b{j}"
      defs := defs ++ chain bn b
      names := names ++ [(b, s!"{bn}_0")]
    let bodyName := fun (b : Cmds) => ((names.find? (·.1 == b)).map (·.2)).getD "Cmds.nil"
    out := out ++ [s!"def {name}_{i} : Cmds := .cons {cmdWith bodyName c} {name}_{i+1}"]
  return defs ++ out

/-- Names of every function a resolved body calls (transitively). -/
partial def calledNames (cs : Cmds) : List String :=
  cs.toList.flatMap go
where
  go : Cmd → List String
    | .call n _ _ b => n :: calledNames b
    | .rcall n _ _ => [n]
    | .exec _ c => go c
    | .retRun c | .retCall c => go c
    | _ => []

/-- Effect texts in program order, callee bodies flattened. Only candidates
    whose sequence equals the reference's can be accepted. -/
partial def effectTexts (cs : Cmds) : List String :=
  cs.toList.flatMap go
where
  go : Cmd → List String
    | .effect t _ => [t]
    | .call _ _ _ b => effectTexts b
    | .rcall n _ _ => [s!"<call {n}>"]
    | .exec _ c => go c
    | .retRun c | .retCall c => go c
    | _ => []

end Mcf.Print
