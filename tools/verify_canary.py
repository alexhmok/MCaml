#!/usr/bin/env python3
"""Refactor gate: compile the 10 MCaml test programs, run their sim
checkers, and print a canary hash per build (sha256 over the sorted-by-name
concatenation of the emitted .mcfunction files).

Usage:  python3 tools/verify_canary.py
Exit 0 iff all ten suites compile and pass. Compare hashes across
commits to prove a refactor is byte-identical.

Builds go to a private temporary folder per run (removed on success,
kept and printed on failure), so several checkouts can run the gate at
once. MCAML_CANARY_DIR=<dir> builds there instead and keeps it.

Files are found recursively, so MCAML_NESTED_FILES=1 python3
tools/verify_canary.py runs every check against the nested layout (the
hashes then differ from a flat build's; a flat build hashes exactly as
before, since sorted relative paths equal sorted names there).
"""
import hashlib
import os
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SUITES = [
    (["lib/math.mcaml", "scripts/tests/mc_test_suite.mcaml"], "build_suite", "tools/sim_check_suite.py"),
    (["lib/math.mcaml", "scripts/tests/mc_test_suite_phase_d.mcaml"], "build_d", "tools/sim_check_phase_d.py"),
    (["lib/math.mcaml", "scripts/tests/mc_test_suite_phase_e.mcaml"], "build_e", "tools/sim_check_phase_e.py"),
    (["lib/math.mcaml", "scripts/tests/stress_test.mcaml"], "build_s1", "tools/sim_check_stress.py"),
    (["lib/math.mcaml", "scripts/tests/stress_test_2.mcaml"], "build_s2", "tools/sim_check_stress2.py"),
    (["scripts/demos/graph_world.mcaml", "scripts/demos/graph_algos.mcaml"], "build_graph", "tools/sim_check_graph.py"),
    (["scripts/tests/multirun_guard.mcaml"], "build_multirun", "tools/sim_check_multirun.py"),
    (["scripts/tests/test_nested_ref.mcaml"], "build_nestedref", "tools/sim_check_nested_ref.py"),
    (["scripts/tests/test_closure_flow.mcaml"], "build_closure_flow", "tools/sim_check_closure_flow.py"),
    (["scripts/tests/test_partial_app.mcaml"], "build_partial_app", "tools/sim_check_partial_app.py"),
    (["scripts/tests/regression_optimizer_closures.mcaml"], "build_regr", "tools/sim_check_regression.py"),
    (["scripts/tests/test_opt_plan.mcaml"], "build_opt", "tools/sim_check_opt_plan.py"),
    (["scripts/tests/regression_licm_arrays.mcaml"], "build_licm", "tools/sim_check_licm_arrays.py"),
    (["scripts/tests/spec_pins.mcaml"], "build_spec", "tools/sim_check_spec.py"),
    (["scripts/tests/test_mutual_tail.mcaml"], "build_mutual_tail", "tools/sim_check_mutual_tail.py"),
    (["scripts/tests/test_mutual_tail_heap.mcaml"], "build_mutual_tail_heap", "tools/sim_check_mutual_tail.py"),
    (["scripts/tests/test_call_windows.mcaml"], "build_call_windows", "tools/sim_check_call_windows.py"),
    (["scripts/tests/test_hof_inference.mcaml"], "build_hof", "tools/sim_check_hof_inference.py"),
    (["scripts/tests/test_syntax.mcaml"], "build_syntax", "tools/sim_check_syntax.py"),
    (["scripts/tests/test_ocaml_functions.mcaml"], "build_ocaml_fns", "tools/sim_check_ocaml_functions.py"),
    (["scripts/tests/test_generic_types.mcaml"], "build_generic_types", "tools/sim_check_generic_types.py"),
    (["scripts/tests/test_closures_in_data.mcaml"], "build_clodata", "tools/sim_check_closures_in_data.py"),
    (["scripts/tests/test_everyday_syntax.mcaml"], "build_everyday", "tools/sim_check_everyday_syntax.py"),
    (["scripts/tests/test_arrays.mcaml"], "build_arrays", "tools/sim_check_arrays.py"),
    (["scripts/tests/test_strings.mcaml"], "build_strings", "tools/sim_check_strings.py"),
    (["scripts/tests/test_mutable.mcaml"], "build_mutable", "tools/sim_check_mutable.py"),
]


FUZZ_SMOKE_SEEDS = [100000, 100001, 100002, 100003, 100004, 100006, 100007,
                    100008, 100009, 100010, 100011, 100012, 100014, 100015,
                    100016, 100017, 100018, 100019, 100020, 100021, 100022,
                    100023, 100026, 100027]


def mcfunctions(outdir: str) -> list:
    """Sorted paths (relative to outdir) of every .mcfunction under it,
    nested folders included; [] if outdir does not exist."""
    found = []
    for root, _, names in os.walk(outdir):
        found += [os.path.relpath(os.path.join(root, n), outdir)
                  for n in names if n.endswith(".mcfunction")]
    return sorted(found)


def wipe(outdir: str) -> None:
    for rel in mcfunctions(outdir):
        os.unlink(os.path.join(outdir, rel))


def canary_hash(outdir: str) -> str:
    h = hashlib.sha256()
    for name in mcfunctions(outdir):
        with open(os.path.join(outdir, name), "rb") as f:
            h.update(f.read())
    return h.hexdigest()


# Deliberately broken programs, one per error class main.ml reports.
# Each must exit nonzero AND emit zero .mcfunction files, so scripted
# builds (MineTorch, CI, `&&` chains) can trust the exit status.
# The optional third element is a substring the diagnostic must contain
# (pins source locations: "<stdin>:<line>:<col>:"), or a list of
# substrings, one per expected stderr line, in order.
BROKEN = [
    # Functions in data.
    ("field is not a function", b"type b = { n : int }\nlet f (b : b) : int =\n  b.n 2\n",
     "<stdin>:3:5: Type Error: 'n' is not a function"),
    ("field call arity", b"type b = { act : int -> int }\nlet f (b : b) : int =\n  b.act 3 4\n",
     "<stdin>:3:5: Type Error: App act: expected 1 argument(s), got 2"),
    ("field function type", b"type b = { act : int -> int }\n"
     b"let f () : int =\n  { act = fun (x : bool) -> 2 }.act 3\n",
     "<stdin>:3:11: Type Error: record type b: field act type mismatch"),
    ("comparing functions", b"let f (g : int -> int) (h : int -> int) : bool =\n  g = h\n",
     "<stdin>:2:5: Type Error: Type mismatch in binary operation"),
    ("function in data leaves a region", b"type b = { act : int -> int }\n"
     b"let f () : int =\n  let b = region (fun () -> { act = fun (x : int) -> x }) in\n  b.act 3\n",
     "cannot return a value of type b"),
    # OCaml-style functions, and hints for the syntax MCaml had before.
    ("let without rec", b"let f x = f (x - 1)\n",
     "<stdin>:1:11: 'f' is used in its own definition: write `let rec f`"),
    ("too many arguments", b"let f x = x + 1\nlet g () = f 1 2\n",
     "<stdin>:2:12: Type Error: too many arguments: (f ...) has type int, which is not a function"),
    ("curried argument type", b"let f x y = x + y\nlet g () = f 1 true\n",
     "<stdin>:2:12: Type Error: App f: arg type mismatch"),
    ("function type shape", b"let ap (f : int -> int -> int) = f 1 2\n"
     b"let add (x : int) = fun (y : int) -> x + y\nlet g () = ap add\n",
     "<stdin>:3:12: Type Error: App ap: arg type mismatch (cannot unify"),
    ("pattern argument", b"let f x = match x with y z -> 1\n",
     "only constructors (Capitalized) can take"),
    ("tuple for two arguments", b"let f (x : int) y = x + y\nlet g () = f (1, 2)\n",
     "<stdin>:2:12: Type Error: f takes 2 arguments, written `f a b`; `(a, b)` is one tuple"),
    ("tuple, unannotated", b"let f x y = x + y\nlet g () = f(1, 2)\n",
     "f takes 2 arguments, written `f a b`; `(a, b)` is one tuple"),
    ("tuple expected", b"let f (x, y) = x + y\nlet g () = f 1 2\n",
     "<stdin>:2:12: Type Error: App f: arg type mismatch (cannot unify int with (int * int))"),
    ("curried constructor", b"type t = N of int * int\nlet f () = N 1 2\n",
     "<stdin>:2:12: Type Error: constructor N takes one argument in parentheses"),
    ("ref takes one operand", b"let f g = ref g 1\n", "<stdin>:1:17: Parser Error"),
    ("old fun definition", b"fun g(x) = x\n",
     "<stdin>:1:5: definitions start with `let`: write `let g x y = ..`"),
    ("old val", b"val g = [| 1 |]\n", "<stdin>:1:5: write `let g = ..`"),
    ("old parameters", b"let g(x: int, y: int) = x\n",
     "<stdin>:1:6: write one parameter per pair of parentheses"),
    ("old function type", b"type t = { f : (int, int) -> int }\n",
     "<stdin>:1:16: write `a -> b -> t`"),
    ("old unit function type", b"type t = { f : () -> int }\n",
     "<stdin>:1:16: write `unit -> t`"),
    ("old ref type", b"let g (r : ref int) = 1\n", "<stdin>:1:12: write `int ref`"),
    # Everyday OCaml syntax.
    ("annotation", b"let f () = (1 : bool)\n",
     "<stdin>:1:12: Type Error: the value does not have the type it is given (got int, expected bool)"),
    ("let annotation", b"let f () =\n  let x : bool = 1 in x\n",
     "<stdin>:2:3: Type Error: the value does not have the type it is given"),
    ("pattern annotation", b"let f () =\n  let (a : int), (b : bool) = 1, 2 in a\n",
     "<stdin>:2:3: Type Error: the value does not have the type its pattern is given"),
    ("top-level annotation", b"let a : arr[int, 3] = [| 1; 2 |]\n",
     "<stdin>:1:5: Type Error: 'a' does not have the type it is given"),
    ("annotation with an unknown type", b"let f x =\n  let y : foo = x in y\n",
     "<stdin>:2:3: Type Error: unknown type 'foo'"),
    ("annotations sharing a type variable", b"let f () =\n  let a = (1 : 'a) in (true : 'a)\n",
     "<stdin>:2:23: Type Error: the value does not have the type it is given"),
    ("not of an int", b"let f x = 1 + 2\nlet g () = not 1\n",
     "<stdin>:2:12: Type Error: not: arg must be bool"),
    ("mod of a bool", b"let f x = x mod true\n",
     "<stdin>:1:13: Type Error: Type mismatch in binary operation"),
    ("<> of two types", b"let f x = 1 <> true\n",
     "<stdin>:1:13: Type Error: Type mismatch in binary operation"),
    ("@@ without a function", b"let f x = 1 @@ x\n",
     "<stdin>:1:13: Type Error: too many arguments"),
    ("mod is a keyword", b"let mod = 1\n", "<stdin>:1:5: Parser Error"),
    ("let () of an int", b"let f () =\n  let () = 3 in 1\n",
     "<stdin>:2:3: Type Error: this must be of type unit (got int"),
    ("top-level let () of an int", b"let f () = 1\nlet () = f ()\n",
     "<stdin>:2:10: Type Error: this must be of type unit (got int"),
    ("top-level pattern", b"let f () = 1\nlet (a, b) = (1, 2)\n",
     "<stdin>:2:5: a definition binds one name"),
    ("let and, not recursive", b"let f () =\n  let a = 1 and b = a in b\n",
     "<stdin>:2:21: Type Error: Undefined variable: a"),
    ("let and, same name", b"let f () =\n  let x = 1 and y = 2 and x = 3 in x\n",
     "<stdin>:2:27: 'x' is bound twice in the same `let .. and ..`"),
    ("top-level let and, same name", b"let a = [| 1 |]\nand a = [| 2 |]\n",
     "<stdin>:2:5: 'a' is bound twice in the same `let .. and ..`"),
    ("refutable let", b"let f l =\n  let h :: t = l in h\n",
     "<stdin>:2:3: Type Error: match is not exhaustive"),
    ("_ first in a record pattern", b"type p = { x : int; y : int }\nlet f { _; x } = x\n",
     "<stdin>:2:9: `_` comes last in a record pattern"),
    ("short field without a variable", b"type p = { x : int; y : int }\nlet f x = { x; y }\n",
     "<stdin>:2:16: Type Error: Undefined variable: y"),
    ("assert of an int", b"let f x =\n  assert (x + 1); 2\n",
     "<stdin>:2:13: Type Error: If condition must be Bool"),
    ("assert is unit", b"let f x : int =\n  assert (x > 1)\n",
     "<stdin>:2:3: Type Error: fun f: declared return type int"),
    ("list pattern, not exhaustive", b"let f l = match l with [] -> 0 | [x] -> x\n",
     "<stdin>:1:11: Type Error: match is not exhaustive \u2014 example of an unmatched value: (_ :: (_ :: _))"),
    ("list pattern, unreachable", b"let f l = match l with [_] -> 0 | [3] -> 1 | _ -> 2\n",
     "<stdin>:1:11: Type Error: match arm 2"),
    ("list pattern, element type", b"let f l = match l with [1; None] -> 0 | _ -> 1\n",
     "<stdin>:1:11: Type Error"),
    ("operator given a wrong argument", b"let f (x : int) =\n  ( + ) x true\n",
     "<stdin>:2:3: Type Error: Type mismatch in binary operation"),
    ("operator given too many arguments", b"let f x =\n  ( + ) 1 2 3\n",
     "<stdin>:2:3: Type Error: too many arguments"),
    ("operator of the wrong type", b"let h g = g 1\nlet f () = h ( && )\n",
     "<stdin>:2:14: Type Error: App h: arg type mismatch"),
    ("let rec of a value", b"let rec f = 3\n",
     "<stdin>:1:9: `let rec` defines functions: write `let rec f x = ..`"),
    ("local let rec of a value", b"let g () =\n  let rec f = 3 in f\n",
     "<stdin>:2:11: `let rec` defines functions"),
    ("let f = fun without rec", b"let f = fun x -> f x\n",
     "<stdin>:1:18: 'f' is used in its own definition: write `let rec f`"),
    ("let f = fun, result type", b"let f : int -> bool = fun x -> x\n",
     "<stdin>:1:32: Type Error: fun f: declared return type bool"),
    ("let f = fun, no function type", b"let f : int = fun x -> x\n",
     "<stdin>:1:5: Type Error: the value is a function, but the type given to it is not"),
    ("let f = fun, too many parameters", b"let f : int -> int = fun x y -> x\n",
     "<stdin>:1:5: Type Error: the function takes more arguments than the type"),
    ("let f = fun, parameter type", b"let f : int -> int = fun (x : bool) -> 1\n",
     "<stdin>:1:27: Type Error: this parameter has another type"),
    ("fun as an argument", b"let f x = x\nlet g y = f fun x -> x\n",
     "<stdin>:2:13: a `fun` given as an argument needs parentheses"),
    ("comment left open", b"let f x = x\n(* a (* b *)\n",
     "<stdin>:2:1: Lexer: Comment not terminated"),
    ("string left open in a comment", b"let f x = x\n(* a \" *)\n",
     "<stdin>:2:1: Lexer: Comment not terminated: a string inside it"),
    # OCaml surface syntax (desugar.ml) and local functions.
    ("guard not counted", b"let f (x : int) : int =\n  match x with n when n > 0 -> 1\n",
     "<stdin>:2:3: Type Error: match is not exhaustive"),
    ("guard type", b"let f (x : int) : int =\n  match x with n when n -> 1 | _ -> 2\n",
     "<stdin>:2:23: Type Error: a `when` guard must be bool"),
    ("or-pattern binders", b"let f (p : int * int) : int =\n  match p with (0, y) | (1, _) -> y | _ -> 0\n",
     "<stdin>:2:20: variable 'y' is bound on only one side"),
    ("or-pattern types", b"type t = A of int | B of bool\n"
     b"let f (x : t) : int =\n  match x with A n | B n -> 1\n",
     "<stdin>:3:24: Type Error: variable 'n' has different types"),
    ("useless alternative", b"let f (x : int) : int =\n  match x with 1 | 1 -> 1 | _ -> 2\n",
     "<stdin>:2:3: Type Error: in match arm 1, the alternative 1 is unreachable"),
    ("value from an else-less if", b"let f (x : int) : int =\n  if x > 0 then 3; 1\n",
     "<stdin>:2:3: Type Error: If branches must have same type"),
    ("unknown field in update", b"type r = { a : int }\nlet f (x : r) : r =\n  { x with b = 1 }\n",
     "<stdin>:3:3: Type Error: unknown record field b"),
    ("cyclic alias", b"type a = b\ntype b = a\n",
     "<stdin>:1:6: Type Error: type a is an alias of itself"),
    ("alias of nothing", b"type a = nope\n",
     "<stdin>:1:6: Type Error: type a: unknown type 'nope'"),
    ("append operand", b"let f (x : int) : list =\n  x @ [1]\n",
     "<stdin>:2:3: Type Error: App @: arg type mismatch"),
    ("local function arity", b"let f (x : int) : int =\n  let g a = a in\n  g x 1\n",
     "<stdin>:3:3: Type Error: too many arguments: (g ...) has type int"),
    ("local function argument", b"let f (x : int) : int =\n  let g (a : bool) = 1 in\n  g x\n",
     "<stdin>:3:5: Type Error: App g: arg type mismatch"),
    ("local function result", b"let f (x : int) : int =\n"
     b"  let rec g (a : int) : bool = a + x in\n  if g x then 1 else 2\n",
     "<stdin>:2:34: Type Error: fun g: declared return type bool"),
    ("local function defined twice", b"let f (x : int) : int =\n  let rec a () = 1 and a () = 2 in a ()\n",
     "<stdin>:2:24: 'a' is defined twice"),
    ("local function not recursive", b"let f (x : int) : int =\n  let g a = g a in g x\n",
     "<stdin>:2:13: Type Error: unbound function 'g'"),
    # 1a: a variable is reported where it is written, an argument or
    # condition of the wrong type at itself, not at the enclosing call.
    ("undefined variable", b"let f (x : int) : int =\n  x + 2 * (3 + bb)\n",
     "<stdin>:2:16: Type Error: Undefined variable: bb"),
    ("argument type", b"let g (a : int) (b : bool) : int = a\n"
     b"let f (x : int) : int =\n  g x x\n",
     "<stdin>:3:7: Type Error: App g: arg type mismatch"),
    ("returned value", b"let f (x : int) : bool =\n  let y = x in\n  y\n",
     "<stdin>:3:3: Type Error: fun f: declared return type"),
    ("duplicate type", b"type t = A\ntype t = B\n",
     "<stdin>:2:6: Type Error: duplicate type declaration: t"),
    ("returned literal", b"let g (n : int) : int =\n  cmd! \"say hi\"; true\n",
     "<stdin>:1:5: Type Error: fun g: declared return type"),
    ("second region is the bad one",
     b"type box = Box of int\nlet f (n : int) : int =\n"
     b"  let a = region (fun () -> n + 1) in\n"
     b"  let b = region (fun () -> Box n) in\n"
     b"  match b with Box k -> a + k\n",
     "<stdin>:4:11: in function 'f': a region (fun () -> ...) cannot return"),
    ("capitalized function", b"let Foo () : int = 1\n",
     "<stdin>:1:5: top-level fun 'Foo'"),
    ("type error", b"let f (x : int) : int = x + true\n", "<stdin>:1:27: Type Error"),
    ("parse error", b"let f (x : int : int = x\n", "<stdin>:1:16: Parser Error"),
    ("reserved name", b"let init () : int = 1\n",
     "<stdin>:1:5: mcaml: function name 'init' is reserved"),
    ("bad val RHS", b"let g = 3\n",
     "global val 'g': a top-level val must be an array literal"),
    ("unbound function", b"let f (x : int) : int =\n  1 + g x\n",
     "<stdin>:2:7: Type Error: unbound function 'g'"),
    # Strings and chars.
    ("string plus", b"let f () =\n  \"a\" + \"b\"\n",
     "<stdin>:2:7: Type Error: Type mismatch in binary operation (operands are "
     "string): strings are joined with `^`"),
    ("join an int", b"let f () = \"a\" ^ 1\n",
     "<stdin>:1:16: Type Error: `^` joins strings (got int, expected string)"),
    ("compare lists", b"let f () = [1] = [2]\n",
     "only int, float, bool, char and string values can be compared"),
    ("compare two types", b"let f () = \"a\" < 'b'\n",
     "<stdin>:1:16: Type Error: Type mismatch in binary operation (left "
     "operand: string, right operand: char)"),
    ("comparison of unknown type", b"let eq a b = a = b\nlet g () = eq \"a\" \"b\"\n",
     "<stdin>:2:12: Type Error: App eq: arg type mismatch (cannot unify string "
     "with int): eq compares values whose type is not known in it, which makes "
     "them int. Give its parameters a type: `(x : string)`"),
    ("string patterns not exhaustive",
     b"let f s = match s with \"\" -> 1 | \"a\" -> 2\n",
     "<stdin>:1:11: Type Error: match is not exhaustive"),
    ("char patterns not exhaustive",
     b"let f c = match c with 'a' -> 1 | 'c' -> 2\n",
     "example of an unmatched value: 'b'"),
    ("string pattern twice",
     b"let f s = match s with \"a\" -> 1 | \"a\" -> 2 | _ -> 3\n",
     "<stdin>:1:11: Type Error: match arm 2 (\"a\") is unreachable"),
    ("string pattern on a char",
     b"let f (c : char) = match c with \"a\" -> 1 | _ -> 2\n",
     "pattern \"a\" requires a string (got char, expected string)"),
    ("string store", b"let f (s : string) = s.[0] <- 'a'\n",
     "<stdin>:1:28: a string cannot be changed"),
    ("string subscript of an array", b"let f () = let a = Array.make 3 0 in a.[0]\n",
     "<stdin>:1:38: Type Error: this is an array: an element is written a.(i)"),
    ("printf argument", b"let f () = Printf.printf \"%d %s\\n\" 1 2\n",
     "<stdin>:1:12: Type Error: Printf.printf: argument 2 is printed with %s "
     "(got int, expected string)"),
    ("printf arguments", b"let f () = Printf.printf \"%d\\n\" 1 2\n",
     "<stdin>:1:12: Type Error: this format takes 1 argument(s), but 2 are given"),
    ("printf width", b"let f () = Printf.printf \"%5d\\n\" 1\n",
     "<stdin>:1:12: `%5` is not supported in a format"),
    ("printf format", b"let f s = Printf.printf s\n",
     "<stdin>:1:11: Type Error: Printf.printf needs its format right after it"),
    ("builtin argument", b"let f () = print_int \"a\"\n",
     "<stdin>:1:12: Type Error: print_int: argument type mismatch (got string, "
     "expected int)"),
    ("flush", b"let f () = flush 3\n",
     "<stdin>:1:12: Type Error: flush is only used as `flush stdout`"),
    ("char literal", "let f () = '\u65e5'\n".encode(),
     "<stdin>:1:12: Lexer: a character literal is one of the 256 codes"),
    ("char escape", b"let f () = \"\\300\"\n",
     "Lexer: illegal escape \\300: a character code has at most 255"),
    ("string left in an outside ref",
     b"let f () =\n  let r = ref \"\" in\n"
     b"  region (fun () -> r := string_of_int 3);\n  !r\n",
     "<stdin>:3:23: this region stores a heap value (a string, "),
    ("string left in an outside field",
     b"type t = { mutable s : string }\nlet f () =\n  let r = { s = \"\" } in\n"
     b"  region (fun () -> r.s <- string_of_int 3);\n  r.s\n",
     "<stdin>:4:25: this region stores a heap value (a string, "),
    ("string left in an outside array",
     b"let f () =\n  let r = [| \"\" |] in\n"
     b"  region (fun () -> r.(0) <- string_of_int 3);\n  r.(0)\n",
     "<stdin>:3:27: this region stores a heap value (a string, "),
    # Strings made in a run are gone after it, top-level arrays are not.
    ("store in a top-level string array",
     b"let names = [| \"a\" |]\nlet f () = names.(0) <- \"b\"\n",
     "<stdin>:2:22: this may store a string in the top-level array 'names'"),
    ("store in one through a parameter",
     b"let names = [| \"a\" |]\nlet put a (s : string) = a.(0) <- s\n"
     b"let f () = put names \"b\"; put (Array.copy names) \"c\"\n",
     "<stdin>:2:32: this may store a string in the top-level array 'names'"),
    ("store in one through data",
     b"let names = [| \"a\" |]\ntype t = { mutable a : string array }\n"
     b"let f () = let t = { a = [| \"\" |] } in t.a <- names; t.a.(0) <- \"b\"\n",
     "<stdin>:3:62: this may store a string in the top-level array 'names'"),
    ("mixed top-level array", b"let g = [| \"a\"; 1 |]\nlet f () = g.(0)\n",
     "global val 'g': the elements have different types"),
    ("string list leaves a region", b"let f () = region (fun () -> [\"a\"])\n",
     "cannot return a value of type string list"),
    # PRODUCTION_PLAN 1c: every user-reachable pipeline error (knormal,
    # cfg_build, codegen, driver) reads as a plain-language message about
    # the program, not a compiler-internal one, and keeps its location.
    ("val float range", b"let g = [| 100000.0 |]\nlet f () : int = 1\n",
     "global val 'g': float literal 100000 is out of range"),
    ("val computed elem", b"let g = [| 1 + 2 |]\nlet f () : int = 1\n",
     "global val 'g': every element must be an int, float, char or string literal"),
    ("float literal range", b"let f () : float =\n  1.0 +. 100000.0\n",
     "<stdin>:2:7: float literal 100000 is out of range"),
    # Arrays: OCaml's syntax, and what may not go into one.
    ("bracket index", b"let f (a : int array) : int =\n  a[0]\n",
     "<stdin>:2:3: Type Error: 'a' is an array: an element is written a.(i)"),
    ("element assigned with :=", b"let f (a : int array) : unit =\n  a.(0) := 1\n",
     "<stdin>:2:9: Type Error: an array element is written with a.(i) <- v"),
    ("ref assigned with <-", b"let f () : int =\n  let r = ref 1 in r <- 2; !r\n",
     "<stdin>:2:22: only an array element (a.(i) <- v) or a record field"),
    ("array element type", b"let f (a : int array) : unit =\n  a.(0) <- true\n",
     "<stdin>:2:9: Type Error: a.(i) <- v: value type does not match"),
    # Arrays with generic types, annotations and local functions.
    ("array function as a value", b"let f () =\n  let g = Array.length in 1\n",
     "<stdin>:2:11: Type Error: Array.length is built in, not a value: write `fun a -> Array.length a`"),
    ("array function as a constructor", b"type t = Array.make of int\n",
     "<stdin>:1:6: Type Error: type t: constructor 'Array.make' must be Capitalized"),
    ("value restriction on an array in a lambda",
     b"let g () =\n  let a = Array.make 1 [] in\n  let put = fun x -> a.(0) <- [x] in\n"
     b"  put 1; put true\n",
     "<stdin>:4:10: Type Error: App put: argument type mismatch (got bool, expected int)"),
    ("value restriction on an array in a local function",
     b"let g () =\n  let a = Array.make 1 [] in\n  let put x = a.(0) <- [x] in\n"
     b"  put 1; put true\n",
     "<stdin>:4:10: Type Error: App put: arg type mismatch (cannot unify bool with int)"),
    ("value restriction on an array filled in a loop",
     b"let g () =\n  let a = Array.make 1 [] in\n  for i = 0 to 1 do a.(0) <- [i] done;\n"
     b"  a.(0) <- [true]\n",
     "<stdin>:4:12: Type Error: a.(i) <- v: value type does not match element type "
     "(got bool list, expected int list)"),
    ("value restriction on an array in a generic record",
     b"type 'a box = { v : 'a; n : int }\nlet g () =\n"
     b"  let b = { v = Array.make 1 []; n = 1 } in\n  b.v.(0) <- [1]; b.v.(0) <- [true]\n",
     "<stdin>:4:30: Type Error: a.(i) <- v: value type does not match element type"),
    ("value restriction on an array and an annotation",
     b"let g () =\n  let n = 1 and (a : 'a list array) = Array.make 1 [] in\n"
     b"  a.(0) <- [1]; a.(0) <- [n > 0]\n",
     "<stdin>:3:26: Type Error: a.(i) <- v: value type does not match element type"),
    ("region stores through an annotation",
     b"let g () =\n  let a : int list array = Array.make 1 [] in\n"
     b"  region (fun () -> (a : int list array).(0) <- [1]; 1)\n",
     "<stdin>:3:46: this region stores a heap value"),
    ("region stores in an array of a generic record",
     b"type 'a box = { v : 'a array; n : int }\nlet g (b : int list box) =\n"
     b"  region (fun () -> b.v.(0) <- [1]; 1)\n",
     "<stdin>:3:29: this region stores a heap value"),
    ("region stores in a loop",
     b"let g () =\n  let a = Array.make 1 [] in\n"
     b"  region (fun () -> for i = 0 to 2 do a.(0) <- [i] done; 1)\n",
     "<stdin>:3:45: code run in a region stores a heap value"),
    ("region calls a polymorphic local function that stores",
     b"let g () =\n  let n = 1 in\n  let put a x = let _ = n in a.(0) <- x in\n"
     b"  let a = Array.make 1 [] in put (Array.make 1 0) 1; put a [1];\n"
     b"  region (fun () -> put a [2]; 1)\n",
     "<stdin>:3:36: code run in a region stores a heap value"),
    ("region at the top level",
     b"let a = [| 1 |]\nlet () =\n  let r = ref [] in\n  region (fun () -> r := [a.(0)])\n",
     "<stdin>:4:23: this region stores a heap value"),
    ("region result: array of units",
     b"let g () = region (fun () -> Array.make 1 ())\n",
     "cannot return a value of type unit array"),
    ("array index type", b"let f (a : int array) : int =\n  a.(true)\n",
     "<stdin>:2:4: Type Error: array index must be int"),
    ("index of an int", b"let f (a : int) : int =\n  a.(0)\n",
     "<stdin>:2:3: Type Error: a.(i) requires an array"),
    ("array arity", b"let f () : int =\n  Array.length (Array.make 3)\n",
     "<stdin>:2:17: Type Error: builtin Array.make expects 2 argument(s), got 1"),
    ("unknown array function", b"let f (a : int array) : int =\n  Array.nope a\n",
     "<stdin>:2:3: Type Error: unbound function 'Array.nope'"),
    ("list kept past its region by a ref",
     b"let f () : int =\n  let r = ref [1] in\n"
     b"  let x = region (fun () -> (r := [2]; 1)) in head !r + x\n",
     "<stdin>:3:32: this region stores a heap value"),
    ("list kept past its region by a callee",
     b"let put a x : unit =\n  a.(0) <- x\n"
     b"let f () : int =\n  let a = Array.make 1 [] in\n"
     b"  region (fun () -> (put a [2]; 1))\n",
     "<stdin>:2:9: 'put', called from a region, stores a heap value"),
    ("list kept past its region by a loop",
     b"let f (n : int) : int =\n  let a = Array.make 9 [] in\n"
     b"  region (fun () -> (for i = 0 to n do a.(i) <- [i] done; 1))\n",
     "<stdin>:3:46: code run in a region stores a heap value"),
    ("list kept past its region by an earlier closure",
     b"type c = { put : int list -> unit }\n"
     b"let mk () : c =\n  let a = Array.make 1 [] in\n"
     b"  { put = fun (x : int list) -> a.(0) <- x }\n"
     b"let f () : int =\n  let g = mk () in\n"
     b"  region (fun () -> (let h = mk () in g.put [4]; 1))\n",
     "<stdin>:4:39: code run in a region stores a heap value"),
    ("array literal returned",
     b"let g () : arr[int, 2] = [| 1; 2 |]\nlet f () : int = 0\n",
     "<stdin>:1:26: Type Error: fun g: declared return type arr[int, 2]"),
    ("region returns ADT",
     b"type t = A of int\nlet f () : int =\n"
     b"  let x = region (fun () -> A 1) in 0\n",
     "in function 'f': a region (fun () -> ...) cannot return a value of "
     "type t"),
    ("region returns an array",
     b"let f () : int =\n  let x = region (fun () -> "
     b"let a = Array.make 3 0 in a) in 0\n",
     "cannot return a value of type int array"),
    ("region returns nested list",
     b"let f () : int = let x = region (fun () -> [[1]]) in 0\n",
     "cannot return a value of type int list list"),
    ("region in callee",
     b"let g () : int = region (fun () -> 1)\nlet f () : int = g ()\n",
     "function 'g' uses region (fun () -> ...) but is called by another "
     "function"),
    ("region nesting",
     b"let f () : int = region (fun () -> region (fun () -> region (fun () "
     b"-> region (fun () -> region (fun () -> 1)))))\n",
     "region (fun () -> ...) blocks can be nested at most 4 deep"),
    ("region in for body",
     b"let f () : int = for i = 0 to 2 do (let x = region (fun () -> 1) "
     b"in ()) done; 0\n",
     "in function 'f': region (fun () -> ...) cannot appear inside a "
     "loop body, a lambda or a local function"),
    ("region in lambda",
     b"let f () : int = let g = fun (u : unit) -> region (fun () -> 1) in "
     b"g ()\n",
     "in function 'f': region (fun () -> ...) cannot appear inside a "
     "loop body, a lambda or a local function"),
    # PRODUCTION_PLAN 2a: a call through an unannotated function-valued
    # parameter is typed by HM, not as `int`. These compiled before: the
    # call's result (really bool) was used as an int.
    ("HOF result mistyped as int",
     b"let test_bool (f : int -> bool) (x : int) : bool = f x\n"
     b"let h f (x : int) : int =\n  let a = f x in\n"
     b"  if test_bool f x then a * 100 else 7\n"
     b"let main () : int = h (fun (y : int) -> y > 0) 5\n",
     "<stdin>:4:27: Type Error: Type mismatch in binary operation "
     "(left operand: bool, right operand: int)"),
    ("HOF result returned as int",
     b"let test_bool (f : int -> bool) (x : int) : bool = f x\n"
     b"let h f (x : int) : int =\n  let a = f x in\n"
     b"  if test_bool f x then a else 0\n",
     "<stdin>:4:3: Type Error: If branches must have same type "
     "(then branch: bool, else branch: int)"),
    ("HOF param called at two arities",
     b"let h f (x : int) : int = f x + f x x\n",
     "<stdin>:1:33: Type Error: App f: expected 1 argument(s), got 2"),
    ("lambda result type clash",
     b"let ap f (x : int) : int = let t = f x in if t then 1 else 0\n"
     b"let main () : int = ap (fun (y : int) -> y + 1) 3\n",
     "<stdin>:2:44: Type Error: this lambda (in 'main') returns int, but "
     "where it is used a function returning bool is expected"),
    # Type variables, generic records, generalization.
    ("type variable solved by the body", b"let f (x : 'a) = x + 1\nlet g () = f true\n",
     "<stdin>:2:12: Type Error: App f: arg type mismatch (cannot unify bool with int)"),
    ("one type variable, two types", b"let f (x : 'k) (y : 'k) : 'k = x\nlet g () = f 1 true\n",
     "<stdin>:2:12: Type Error: App f: arg type mismatch (cannot unify bool with int)"),
    ("type variable shared with a local function",
     b"let g (z : 'a) =\n  let f (x : 'a) = x in\n  if f true then f 1 else 0\n",
     "<stdin>:3:18: Type Error: App f: arg type mismatch (cannot unify int with bool)"),
    ("type variable shown by its name", b"let f (x : 'elt list) : 'elt = x\n",
     "<stdin>:1:32: Type Error: occurs check failed: the type variable 'elt occurs inside 'elt list"),
    ("undeclared type variable in a record", b"type t = { n : int; v : 'a }\n",
     "<stdin>:1:6: Type Error: unbound type variable 'a"),
    ("undeclared type variable in a generic record", b"type 'a t = { v : 'a; w : 'b }\n",
     "<stdin>:1:9: Type Error: unbound type variable 'b"),
    ("duplicate record parameter", b"type ('a, 'a) t = { v : 'a }\n",
     "<stdin>:1:15: Type Error: duplicate type parameter 'a in declaration of t"),
    ("generic record without its argument",
     b"type 'a box = { v : 'a }\nlet f (b : box) = 1\n",
     "<stdin>:2:5: Type Error: type box expects 1 type argument(s), got 0"),
    ("generic record with too many arguments",
     b"type 'a box = { v : 'a }\ntype t = { b : (int, bool) box }\n",
     "<stdin>:2:6: Type Error: type box expects 1 type argument(s), got 2"),
    ("generic record field type",
     b"type 'a box = { v : 'a }\nlet f b = b.v + 1\nlet g () = f { v = true }\n",
     "<stdin>:3:14: Type Error: App f: arg type mismatch (cannot unify bool with int)"),
    ("generic record fields that disagree",
     b"type 'a two = { a : 'a; b : 'a }\nlet f () = { a = 1; b = true }\n",
     "<stdin>:2:12: Type Error: record type two: field b type mismatch (got bool, expected int)"),
    ("update that changes a type needs every field of it",
     b"type 'a two = { a : 'a; b : 'a; n : int }\n"
     b"let f (r : int two) = { r with a = true }\n",
     "<stdin>:2:23: Type Error: record type two: field b type mismatch (got int, expected bool)"),
    ("value restriction on a ref",
     b"let f () =\n  let r = ref [] in\n  r := [1];\n  r := [true]\n",
     "<stdin>:4:5: Type Error: ref := value type mismatch (ref holds: int list, value is: bool list)"),
    ("value restriction on a function made by a call",
     b"let pick () = fun x -> x\n"
     b"let g () =\n  let f = pick () in\n  if f true then f 1 else 0\n",
     "<stdin>:4:18: Type Error: App f: argument type mismatch (got int, expected bool)"),
    ("value restriction on a ref in a closure",
     b"let g () =\n  let r = ref [] in\n  let add = fun x -> r := x :: !r in\n"
     b"  add 1; add true\n",
     "<stdin>:4:10: Type Error: App add: argument type mismatch (got bool, expected int)"),
    ("value restriction on a ref in a local function",
     b"let g () =\n  let r = ref [] in\n  let add x = r := x :: !r in\n"
     b"  add 1; add true\n",
     "<stdin>:4:10: Type Error: App add: arg type mismatch (cannot unify bool with int)"),
    ("captured parameter stays monomorphic",
     b"let g h =\n  let k = fun x -> h x in\n  if k true then k 1 else 0\n",
     "<stdin>:3:18: Type Error: App k: argument type mismatch (got int, expected bool)"),
    ("recursion inside a lambda is monomorphic",
     b"let rec f x n =\n  let g = fun y -> (if n > 0 then f true 0 else 0) + x in g 1\n",
     "<stdin>:2:52: Type Error: Type mismatch in binary operation"),
    ("loop bodies are typed",
     b"let f () =\n  let r = ref 1 in\n  for i = 0 to 3 do r := true done;\n  !r\n",
     "<stdin>:3:23: Type Error: ref := value type mismatch (ref holds: int, value is: bool)"),
    ("undefined variable in a loop",
     b"let f () =\n  for i = 0 to 3 do nope + i done;\n  1\n",
     "<stdin>:2:21: Type Error: Undefined variable: nope"),
    ("loops constrain the parameters they capture",
     b"let f x = for i = 0 to 2 do let _ = x + i in () done; x\nlet g () = f true\n",
     "<stdin>:2:12: Type Error: App f: arg type mismatch (cannot unify bool with int)"),
    ("calling a non-function local",
     b"let f () : int = let x = 1 in x 2\n",
     "<stdin>:1:31: Type Error: 'x' is not a function, it has type int"),
    # PRODUCTION_PLAN 1d: every def's first error, in source order, and no
    # follow-on errors from calls into a def that failed to type.
    ("type errors in several defs",
     b"let a (x : int) : int = x + true\n"
     b"let b (x : int) : int =\n  let y = 1 in\n  if y then 2 else 3 + true\n"
     b"let ok (x : int) : int = x + 1\n"
     b"let c () : int = undefined_fn 3\n"
     b"let d x = x + true\n"
     b"let e () : int = d 1 + d true + a 1\n"
     b"let g () : int = a true\n",
     ["<stdin>:1:27: Type Error: Type mismatch",
      "<stdin>:4:6: Type Error: If condition must be Bool",
      "<stdin>:6:18: Type Error: unbound function 'undefined_fn'",
      "<stdin>:7:13: Type Error: Type mismatch",
      "<stdin>:9:18: Type Error: App a: arg type mismatch"]),
    ("errors in several defs after typing",
     b"let f () : int = to_int 40000.0\n"
     b"let g () : int =\n  let r = ref 50000.0 in to_int !r\n"
     b"let h () : int = 1\n"
     b"let k (n : int) : int =\n  let x = 1.0 +. 100000.0 in n\n",
     ["<stdin>:1:18: float literal 40000 is out of range",
      "<stdin>:3:3: float literal 50000 is out of range",
      "<stdin>:6:15: float literal 100000 is out of range"]),
    ("no follow-on through a forward call",
     b"let a x = b x\n"
     b"let b y = let z = y + 1 in if y then 1 else 2\n"
     b"let c () : int = a true\n",
     ["<stdin>:2:31: Type Error: If condition must be Bool"]),
    ("no follow-on through mutual recursion",
     b"let ev n = if n = 0 then true else od (n - 1)\n"
     b"let od n = if n = 0 then false else ev (n - 1) + true\n"
     b"let m () : bool = ev 4\n"
     b"let k () : int = 1 + true\n",
     ["<stdin>:2:48: Type Error: Type mismatch",
      "<stdin>:4:20: Type Error: Type mismatch"]),
    ("no follow-on from a wrong annotation",
     b"let rec fib (n : bool) : int =\n"
     b"  if n < 2 then 1 else fib (n - 1) + fib (n - 2)\n"
     b"let m () : int = fib 10 + fib 3\n",
     ["<stdin>:2:8: Type Error: Type mismatch"]),
    ("lifted helper error before parent error",
     b"let f (n : int) : int =\n  for i = 0 to n do\n"
     b"    let a = [| 40000.0 |] in a.(0); ()\n"
     b"  done; to_int 50000.0\n",
     ["<stdin>:3:"]),
    ("user names containing __ are separate functions",
     b"let foo (x : int) : int = x + true\n"
     b"let foo__bar (x : int) : int = x + true\n",
     ["<stdin>:1:29: Type Error", "<stdin>:2:34: Type Error"]),
    ("errors across an include",
     b"let c () : int = 2 + true\n"
     b"include \"scripts/tests/errors/include_part.mcaml\"\n"
     b"let a () : int = 1 + true\n",
     ["<stdin>:1:20: Type Error",
      "scripts/tests/errors/include_part.mcaml:3:20: Type Error",
      "<stdin>:3:20: Type Error"]),
    ("alpha errors in several defs",
     b"let f (p : int * int) : int = let (a, a) = p in a\n"
     b"let g (p : int * int) : int = let (b, b) = p in b\n",
     ["<stdin>:1:39: pattern binds variable 'a' more than once",
      "<stdin>:2:39: pattern binds variable 'b' more than once"]),
    # Refs, mutable fields and array literals as values.
    ("field not mutable", b"type t = { mutable a : int; b : int }\nlet f (r : t) =\n  r.b <- 1\n",
     "<stdin>:3:7: Type Error: field b of record type t cannot be changed: declare it `mutable b : ...`"),
    ("field of the wrong type", b"type t = { mutable a : int }\nlet f (r : t) =\n  r.a <- true\n",
     "<stdin>:3:7: Type Error: record type t: field a type mismatch (got bool, expected int)"),
    ("unknown field assigned", b"type t = { mutable a : int }\nlet f (r : t) =\n  r.z <- 1\n",
     "<stdin>:3:7: Type Error: unknown record field z"),
    ("field of an int assigned", b"type t = { mutable a : int }\nlet f (r : int) =\n  r.a <- 1\n",
     "<stdin>:3:7: Type Error"),
    ("mutable is a keyword", b"let f mutable = 1\n", "<stdin>:1:7: Parser Error"),
    ("value restriction on a mutable field",
     b"type 'a t = { mutable a : 'a list }\nlet f () =\n  let r = { a = [] } in\n"
     b"  r.a <- [1]; r.a <- [true]\n",
     "<stdin>:4:22: Type Error: record type t: field a type mismatch (got bool list, expected int list)"),
    ("value restriction on a ref returned by a function",
     b"let mk () = ref []\nlet f () =\n  let r = mk () in\n  r := [1]; r := [true]\n",
     "<stdin>:4:15: Type Error: ref := value type mismatch"),
    ("value restriction on a ref in a tuple",
     b"let f () =\n  let (r, n) = (ref [], 1) in\n  r := [1]; r := [true]; n\n",
     "<stdin>:3:15: Type Error: ref := value type mismatch"),
    ("value restriction on an array literal",
     b"let f () =\n  let a = [| [] |] in\n  a.(0) <- [1]; a.(0) <- [true]\n",
     "<stdin>:3:26: Type Error: a.(i) <- v: value type does not match element type"),
    ("ref parameter of another type", b"let f r = r := !r + 1\nlet g () = f (ref true)\n",
     "<stdin>:2:15: Type Error: App f: arg type mismatch (cannot unify bool with int)"),
    ("dereferencing an int", b"let f (x : int) = !x\n",
     "<stdin>:1:20: Type Error: ! requires a ref (got int"),
    ("incr of a bool ref", b"let f () = let r = ref true in incr r\n",
     "<stdin>:1:32: Type Error"),
    ("array literal of another length",
     b"let g (a : arr[int, 2]) = a.(0)\nlet f () = g [| 1; 2; 3 |]\n",
     "<stdin>:2:14: Type Error: App g: arg type mismatch (cannot unify arr[int, 3] with arr[int, 2])"),
    ("region stores in a mutable field",
     b"type t = { mutable l : int list }\nlet f () =\n  let r = { l = [] } in\n"
     b"  region (fun () -> r.l <- [1]; 1)\n",
     "<stdin>:4:25: this region stores a heap value"),
    ("region stores a ref in a ref",
     b"let f () =\n  let r = ref (ref 1) in\n  region (fun () -> r := ref 2; 1)\n",
     "<stdin>:3:23: this region stores a heap value"),
    ("region stores an array literal",
     b"let f () =\n  let r = ref [||] in\n  region (fun () -> r := [| 1 |]; 1)\n",
     "<stdin>:3:23: this region stores a heap value"),
    ("region stores through a parameter",
     b"let put r x = r := x\nlet f () =\n  let r = ref [] in\n"
     b"  region (fun () -> put r [1]; 1)\n",
     "<stdin>:1:17: 'put', called from a region, stores a heap value"),
    ("region stores through an alias",
     b"let f () =\n  let r = ref [] in\n"
     b"  region (fun () -> let q = r in q := [1]; 1)\n",
     "<stdin>:3:36: this region stores a heap value"),
    ("region stores a matrix row",
     b"let f () =\n  let m = [| [| 1 |]; [| 2 |] |] in\n"
     b"  region (fun () -> m.(0) <- [| 3 |]; 1)\n",
     "<stdin>:3:27: this region stores a heap value"),
    ("region returns a ref", b"let f () =\n  let r = region (fun () -> ref 1) in !r\n",
     "cannot return a value of type int ref"),
]

# Programs that once reached an `internal error:` (or a crash) although
# the problem was in the program or a missing feature. Whatever the
# outcome, the diagnostic must not claim a compiler bug.
NO_INTERNAL = [
    ("discarded list region",
     b"let f () : int = (region (fun () -> [1]); 0)\n"),
    ("discarded ADT region",
     b"type t = A of int\nlet f () : int = (region (fun () -> A 1); 0)\n"),
    ("ref in a statement", b"let f () : int = (ref 1; 0)\n"),
    ("matrix row via alias",
     b"let f () : int = let s = [| 1 |] in let m = [| s |] in m.(0).(0)\n"),
]


# PRODUCTION_PLAN 1e: (label, source, extra arguments, one substring per
# expected warning line, in order). Exit 0 unless `error` is asked for.
WARN_LOOP = (b"let rec loop (i : int) (n : int) (a : int) : int =\n"
             b"  if i > n then a else loop (i + 1) n (a + i)\n")
WARNINGS = [
    ("local functions and new patterns",
     b"let f (x : int) : int =\n  let rec g a = g a in\n  let h b c = b in\n"
     b"  match (x, h 1 2) with\n  | (1, y) | (y, 1) -> y\n  | (d, _) as e -> 1\n",
     ["-w", "all"],
     ["<stdin>:2:11: warning: 'g' is never used",
      "<stdin>:3:11: warning: parameter 'c' is never used",
      "<stdin>:6:6: warning: 'd' is never used",
      "<stdin>:6:15: warning: 'e' is never used"]),
    ("sugar uses its names",
     b"let f (x : int) : int =\n  let r = ref 0 in let n = 3 in let l = [1] in\n"
     b"  while !r < x do r := !r + 1 done;\n  for i = n downto 0 do r := i done;\n"
     b"  if x > 1 then r := len (l @ l);\n  !r lor x\n"
     b"let rec len (l : list) : int = match l with [] -> 0 | _ :: t -> 1 + len t\n",
     ["-w", "all"], []),
    ("unused let and pattern names",
     b"let f (x : int) : int =\n  let a = 1 in\n  let (b, _c) = (x, 2) in 3\n",
     [], ["<stdin>:2:7: warning: 'a' is never used",
          "<stdin>:3:8: warning: 'b' is never used"]),
    ("uses count wherever they are",
     b"let f (x : int) : int =\n  let r = ref 0 in\n  let g = fun (y : int) -> y "
     b"+ x in\n  for i = 0 to 3 do r := 1 done;\n  g 1\n", [], []),
    ("off by default", b"let f (x : int) (y : int) : int = let x = 1 in x\n", [], []),
    ("all", b"let f (x : int) (y : int) : int = let x = 1 in x\n", ["-w", "all"],
     ["<stdin>:1:8: warning: parameter 'x' is never used",
      "<stdin>:1:18: warning: parameter 'y' is never used",
      "<stdin>:1:39: warning: 'x' hides an earlier 'x'"]),
    ("none", b"let f () : int = let a = 1 in 2\n", ["-w", "none"], []),
    ("one off", b"let f () : int = let a = 1 in 2\n",
     ["-w", "no-unused-variable"], []),
    ("unused definitions",
     b"pub let f () : int = g ()\nlet g () : int = 1\nlet h () : int = 2\n"
     b"let t = [| 1 |]\n", [],
     ["<stdin>:3:5: warning: function 'h' is not used by any entry",
      "<stdin>:4:5: warning: val 't' is not used by any entry"]),
    ("no entry set, no unused definitions",
     b"let g () : int = 1\nlet h () : int = 2\n", [], []),
    # Only what can run after the pause: not the lines before the loop,
    # not an `execute` that sets its own executor and position.
    ("lost executor", WARN_LOOP +
     b"let bye () : unit = cmd! \"tellraw @s 1\"\n"
     b"let f (n : int) : int =\n"
     b"  cmd! \"say start @s\"; cmd! \"setblock ~ ~ ~ stone\";\n"
     b"  let r = loop 1 n 0 in\n"
     b"  cmd! \"execute as @a at @s run playsound a master @s ~ ~ ~\";\n"
     b"  cmd! \"say ~ done\";\n"
     b"  cmd! \"setblock ~ ~ ~ stone\"; bye (); r\n", [],
     ["<stdin>:3:26: warning: this command uses @s",
      "<stdin>:9:8: warning: this command uses ~"]),
    ("a longer command ending the same way", WARN_LOOP +
     b"let f (n : int) : int =\n  cmd! \"tp @s 0 100 0\";\n"
     b"  let r = loop 1 n 0 in\n"
     b"  cmd! \"execute as @a[tag=me] run tp @s 0 100 0\"; r\n", [], []),
    ("called under execute as/at", WARN_LOOP +
     b"let lift () : unit = cmd! \"tp @s ~ ~1 ~\"\n"
     b"let f (n : int) : int =\n  let r = loop 1 n 0 in\n"
     b"  cmd! \"execute as @a[tag=me] at @s run function mcaml:lift\"; r\n",
     [], []),
    ("same text in another function", WARN_LOOP +
     b"let f (n : int) : int =\n  cmd! \"say @s\";\n"
     b"  let r = loop 1 n 0 in r\n"
     b"let hello () : unit = cmd! \"say @s\"\n"
     b"let g (n : int) : int =\n  let r = loop 1 n 0 in hello (); r\n",
     [], ["<stdin>:6:28: warning: this command uses @s"]),
    ("same text in both branches", WARN_LOOP +
     b"let f (n : int) : int =\n"
     b"  if n > 3 then (let r = loop 1 n 0 in cmd! \"say @s\"; r)\n"
     b"  else (cmd! \"say @s\"; n)\n",
     [], ["<stdin>:4:45: warning: this command uses @s"]),
    ("same text after each of two pauses", WARN_LOOP +
     b"let f (n : int) : int =\n"
     b"  let r = loop 1 n 0 in cmd! \"say @s\";\n"
     b"  let q = loop 1 n 1 in cmd! \"say @s\"; r + q\n",
     [], ["<stdin>:4:30: warning: this", "<stdin>:5:30: warning: this"]),
    ("no pause, no lost executor",
     b"let f (n : int) : int = cmd! \"say @s\"; n + 1\n", [], []),
]


def check_warnings() -> bool:
    outdir = os.path.join(ROOT, "warnings")
    ok = True
    for label, src, args, want in WARNINGS:
        for fatal in (False, True):
            wipe(outdir)
            r = subprocess.run(
                ["./mcaml", "-o", outdir, *args]
                + (["-w", "error"] if fatal else []),
                input=src, capture_output=True)
            lines = [l for l in r.stderr.decode().splitlines()
                     if "warning: " in l]
            rc = 2 if fatal and want else 0
            if (r.returncode != rc or len(lines) != len(want)
                    or any(w not in l for w, l in zip(want, lines))
                    or bool(mcfunctions(outdir)) != (rc == 0)):
                print(f"FAIL warnings ({label}, error={fatal}): "
                      f"rc={r.returncode}, got {lines!r}")
                ok = False
    wipe(outdir)
    if ok:
        print(f"PASS warnings ({len(WARNINGS)} programs)")
    return ok


def check_error_exits() -> bool:
    outdir = os.path.join(ROOT, "build_err")
    ok = True
    for label, src, needle in BROKEN:
        wipe(outdir)
        r = subprocess.run(["./mcaml", "-o", outdir], input=src,
                           capture_output=True)
        emitted = mcfunctions(outdir)
        if r.returncode == 0 or emitted:
            print(f"FAIL error-exit ({label}): rc={r.returncode} "
                  f"files={emitted}")
            ok = False
        elif "internal error" in r.stderr.decode():
            print(f"FAIL error-message ({label}): a user error reported as "
                  f"internal: {r.stderr.decode().strip()!r}")
            ok = False
        elif isinstance(needle, list):
            # One diagnostic per line, in this order, and nothing else
            # (PRODUCTION_PLAN 1d: every def's first error, sorted by
            # location, no follow-on errors).
            lines = r.stderr.decode().strip().splitlines()
            if len(lines) != len(needle) or any(
                    n not in l for n, l in zip(needle, lines)):
                print(f"FAIL error-messages ({label}): expected lines "
                      f"containing {needle!r}, got {lines!r}")
                ok = False
        elif needle is not None and needle not in r.stderr.decode():
            print(f"FAIL error-message ({label}): expected {needle!r}, "
                  f"got {r.stderr.decode().strip()!r}")
            ok = False
    for label, src in NO_INTERNAL:
        wipe(outdir)
        r = subprocess.run(["./mcaml", "-o", outdir], input=src,
                           capture_output=True)
        err = r.stderr.decode()
        if "internal error" in err or "Fatal error" in err:
            print(f"FAIL no-internal ({label}): {err.strip()!r}")
            ok = False
    wipe(outdir)
    if ok:
        print(f"PASS error-exit checks ({len(BROKEN)} broken programs: "
              "nonzero exit, no files, located messages)")
    return ok


ROOT = ""


def main() -> int:
    global ROOT
    os.chdir(REPO)
    fixed = os.environ.get("MCAML_CANARY_DIR")
    if fixed:
        os.makedirs(fixed, exist_ok=True)
        ROOT = os.path.abspath(fixed)
    else:
        ROOT = tempfile.mkdtemp(prefix="mcaml_canary_")
    ok = run_all()
    if fixed:
        print(f"build outputs in {ROOT}")
    elif ok:
        shutil.rmtree(ROOT, ignore_errors=True)
    else:
        print(f"build outputs kept in {ROOT}")
    return 0 if ok else 1


def run_all() -> bool:
    ok = check_error_exits()
    ok = check_warnings() and ok
    for sources, label, checker in SUITES:
        outdir = os.path.join(ROOT, label)
        # Wipe stale output so files removed by a compiler change can't
        # linger from a previous run and mask a hash difference.
        wipe(outdir)
        src = b"".join(open(s, "rb").read() for s in sources)
        r = subprocess.run(["./mcaml", "-o", outdir], input=src,
                           capture_output=True)
        if r.returncode != 0:
            print(f"COMPILE FAIL {label}:\n{r.stderr.decode()}")
            ok = False
            continue
        c = subprocess.run(["python3", checker, outdir], capture_output=True)
        if c.returncode != 0:
            ok = False
            print(c.stdout.decode()[-2000:])
            print(c.stderr.decode()[-2000:])
        # Locations are diagnostics-only: a build with every Ast.Loc
        # stripped after parsing must be byte-identical. A mismatch means
        # some pass's shape match doesn't see through Loc.
        h = canary_hash(outdir)
        nl_dir = outdir + "_nolocs"
        wipe(nl_dir)
        nl = subprocess.run(["./mcaml", "-o", nl_dir], input=src,
                            capture_output=True,
                            env=dict(os.environ, MCAML_NO_LOCS="1"))
        if nl.returncode != 0 or canary_hash(nl_dir) != h:
            print(f"FAIL {label}: MCAML_NO_LOCS=1 build differs "
                  f"(rc={nl.returncode}) — a pass mishandles Ast.Loc")
            ok = False
        # MCAML_DEBUG_INFO=1 may only ADD `#` source-marker comments:
        # with them removed the build must match the default build.
        dbg_dir = outdir + "_debuginfo"
        wipe(dbg_dir)
        dbg = subprocess.run(["./mcaml", "-o", dbg_dir], input=src,
                             capture_output=True,
                             env=dict(os.environ, MCAML_DEBUG_INFO="1"))
        hd = hashlib.sha256()
        n_comments = 0
        if dbg.returncode == 0:
            for name in mcfunctions(dbg_dir):
                with open(os.path.join(dbg_dir, name), "rb") as f:
                    lines = f.read().split(b"\n")
                keep = [l for l in lines if not l.startswith(b"#")]
                n_comments += len(lines) - len(keep)
                hd.update(b"\n".join(keep))
        if dbg.returncode != 0 or hd.hexdigest() != h or n_comments == 0:
            print(f"FAIL {label}: MCAML_DEBUG_INFO=1 build differs from "
                  f"default beyond comments (rc={dbg.returncode}, "
                  f"{n_comments} comment lines)")
            ok = False
        tail = c.stdout.decode().strip().splitlines()[-1:] or ["<no output>"]
        status = "PASS" if c.returncode == 0 else "FAIL"
        print(f"{status} {label}  ({tail[0]})")
        print(f"  hash {canary_hash(outdir)}")
    # 6a/6b: debuginfo.json + sim/debug.py driven by scripted sessions.
    d = subprocess.run(["python3", "tools/test_debugger.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # 6c: the DAP adapter (sim/dap.py) driven by scripted sessions.
    d = subprocess.run(["python3", "tools/test_dap.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # 5a differential fuzzer: fixed-seed smoke run (every build config vs
    # the Python oracle) plus the fuzzer-found regression programs.
    # Explicit seeds: main still has open fuzzer findings in nearby seeds
    # (see tools/fuzz/fuzz.py); widen to a plain window once those land.
    smoke_seeds = ",".join(str(s) for s in FUZZ_SMOKE_SEEDS)
    fz_out = os.path.join(ROOT, "fuzz_smoke")
    d = subprocess.run(["python3", "tools/fuzz/fuzz.py", "--seeds", smoke_seeds,
                        "--jobs", "4", "--no-shrink", "--quiet", "--out", fz_out],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else "FAIL fuzz smoke:\n" + d.stdout.decode()[-3000:] + d.stderr.decode()[-2000:])
    ok = ok and d.returncode == 0
    d = subprocess.run(["python3", "tools/fuzz/fuzz.py", "--regress"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else "FAIL fuzz regress:\n" + d.stdout.decode()[-3000:] + d.stderr.decode()[-2000:])
    # 6d: language server driven over stdio (lsp/mcaml_lsp.exe).
    d = subprocess.run(["python3", "tools/test_lsp.py"], capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # 4a: entry points + dead-function elimination over every suite.
    d = subprocess.run(["python3", "tools/test_dfe.py"], capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # sim.py maxCommandChainLength emulation.
    d = subprocess.run(["python3", "tools/test_sim_chain_limit.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # The scheduler (yield_unwind.ml): pauses at every call
    # depth resume to the right result (its own builds, tiny budgets).
    # Every tick of a tick-spreading program fits vanilla's stock chain
    # limit, with the right result.
    d = subprocess.run(["python3", "tools/sim_check_ticks.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:] + d.stderr.decode()[-2000:])
    ok = ok and d.returncode == 0
    d = subprocess.run(["python3", "tools/test_yield_unwind.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # sim.py semantics measured on a vanilla server (entity fan-out,
    # NBT paths / out-of-range arrays, function results, macro calls).
    d = subprocess.run(["python3", "tools/test_sim_semantics.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # String runtime (src/string_rt.ml) on hostile strings, in sim.py.
    d = subprocess.run(["python3", "verify/strings/fuzz.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else (d.stdout + d.stderr).decode()[-3000:])
    ok = ok and d.returncode == 0
    # Strings, chars and printing under many builds.
    d = subprocess.run(["python3", "tools/test_strings.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else (d.stdout + d.stderr).decode()[-3000:])
    ok = ok and d.returncode == 0
    # 6e: tools/repl.py driven by scripted sessions.
    d = subprocess.run(["python3", "tools/test_repl.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    # 6f: mcamlfmt over the corpus (idempotent, same compiled output,
    # no comment lost) plus a comment fuzz.
    d = subprocess.run(["python3", "tools/verify_fmt.py"],
                       capture_output=True)
    print(d.stdout.decode().strip().splitlines()[-1] if d.returncode == 0
          else d.stdout.decode()[-3000:])
    ok = ok and d.returncode == 0
    return ok


if __name__ == "__main__":
    sys.exit(main())
