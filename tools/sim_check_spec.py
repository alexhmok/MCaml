#!/usr/bin/env python3
"""Checker for scripts/tests/spec_pins.mcaml: the docs/SPEC.md rules
no other suite pinned.

Layer 1 runs every entry point in a fresh sim world and compares $ret.
Layer 2 inspects runtime-ABI details (ref slot naming, global vals
persisting across calls). Layer 3 compiles the spec's REJECTION probes
and requires a nonzero exit plus the quoted diagnostic. Every name
below is cited from docs/SPEC.md; keep them in sync.

    ./mcaml -o build_spec < scripts/tests/spec_pins.mcaml
    python3 tools/sim_check_spec.py build_spec
"""
import os
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

VALUES = [
    ("sp01_eval_order_binop", 12),
    ("sp02_eval_order_args", 123),
    ("sp03_and_strict", 1),
    ("sp04_or_strict", 1),
    ("sp05_div_zero_runtime", 7),
    ("sp06_mod_zero_runtime", -7),
    ("sp07_div_zero_const", 8),
    ("sp08_mod_zero_const", -6),
    ("sp09_wrap_runtime", -294967296),
    ("sp10_wrap_folded", -294967295),
    ("sp11_min_div_neg1_runtime", -2147483648),
    ("sp12_for_hi_once", 404),
    ("sp13_for_lo_above_hi", 0),
    ("sp14_to_int_floor", -3),
    ("sp15_float_literal_round", 65537),
    ("sp16_unary_minus", 4010),
    ("sp17_ref_slot", 42),
    ("sp18_global_persists", 11),
    ("sp19_sel_pos_inert", 7),
    ("sp20_nil_handle", -1),
    ("sp21_bool_true", 1),
    ("sp22_float_raw", 196608),
    ("sp23_neg_int_pattern", 2),
    ("sp24_cmd_verbatim", 0),
    ("sp25_ref_shared_by_recursion", 0),
    ("sp26_ref_shared_by_factory", 102),
]

# (name, source, substring the diagnostic must contain)
REJECTS = [
    ("comments_do_not_nest",
     "fun f(): int = (* a (* b *) c *) 1\n", "Parser Error"),
    ("if_without_else_is_unit",
     "fun f(): int = if true then 1\n", "If branches must have same type"),
    ("bool_literal_pattern",
     "fun f(): int = match true with true -> 1 | false -> 0\n",
     "Parser Error"),
    ("callee_must_be_name",
     "fun f(): int = let r = ref (fun (x: int) -> x) in (!r)(1)\n",
     "Parser Error"),
    ("if_cond_must_be_bool",
     "fun f(): int = if 1 then 1 else 0\n", "If condition must be Bool"),
    ("eq_on_bool_rejected",
     "fun f(): bool = true = true\n", "operands are bool"),
    ("eq_on_adt_rejected",
     "type c = A | B\nfun f(): bool = A = B\n", "operands are c"),
    ("for_bound_must_be_int",
     "fun f(): int = (for i = 0 to true do () done); 0\n",
     "cannot unify bool with int"),
    ("ctor_global_namespace",
     "type a = A | B\ntype b = A | C\nfun f(): int = 1\n",
     "constructors share one global namespace"),
    ("record_field_global_namespace",
     "type a = { x : int }\ntype b = { x : int }\nfun f(): int = 1\n",
     "field names share one global namespace"),
    ("type_decl_no_forward_ref",
     "type t = A | B of u\ntype u = C\nfun f(): int = 1\n",
     "no forward references between type declarations"),
    ("record_literal_missing_field",
     "type p = { a : int; b : int }\nfun f(): int = let r = { a = 1 } in r.a\n",
     "is missing field b"),
    ("record_literal_duplicate_field",
     "type p = { a : int; b : int }\n"
     "fun f(): int = let r = { a = 1; b = 2; a = 3 } in r.a\n",
     "mentions field a twice"),
    ("adt_match_inexhaustive",
     "type t = A | B\nfun f(): int = match A with A -> 1\n",
     "example of an unmatched value: B"),
    ("adt_match_redundant",
     "type t = A | B\nfun f(): int = match A with A -> 1 | B -> 2 | A -> 3\n",
     "is unreachable"),
    ("bare_array_literal",
     "fun f(): arr[int, 2] = [| 1; 2 |]\n",
     "an array literal must be bound with let"),
    ("array_alias_rejected",
     "fun f(): int = let a = [| 1; 2 |] in let b = a in b[0]\n",
     "does not name an array literal or array parameter"),
    ("matrix_rows_uniform",
     "fun f(): int = let m = [| [| 1 |]; [| 2; 3 |] |] in 0\n",
     "arrays of int with matching length"),
    ("array_make_zero_init",
     "fun f(): int = let a = array_make(3, 7) in array_get(a, 0)\n",
     "only the initial value 0 is supported"),
    ("array_make_let_rhs",
     "fun g(a: darr): int = array_get(a, 0)\n"
     "fun f(): int = g(array_make(3, 0))\n",
     "must be bound directly with let"),
    ("closure_in_tuple",
     "fun f(): int = let t = (1, fun (x: int) -> x) in 0\n",
     "closures cannot be stored in a tuple"),
    ("region_public_entry_only",
     "fun g(): int = region (fun () -> 1)\nfun f(): int = g()\n",
     "may only appear in an entry-point function"),
    ("region_adt_return",
     "type s = A | B of int\n"
     "fun f(): int = let v = region (fun () -> B(5)) in "
     "match v with A -> 0 | B(x) -> x\n",
     "cannot return a value of type s"),
    ("keyword_not_identifier",
     "fun f(): int = let pos = 1 in pos\n", "Parser Error"),
    ("region_nesting_limit",
     "fun f(): int = region (fun () -> region (fun () -> region (fun () ->"
     " region (fun () -> region (fun () -> 1)))))\n",
     "can be nested at most 4 deep"),
    ("region_in_for_body",
     "fun f(): int = let r = ref 0 in"
     " for i = 0 to 3 do r := !r + region (fun () -> 1) done; !r\n",
     "cannot appear inside a loop body, a lambda or a local function"),
    ("region_list_walker_int_only",
     "fun f(): int = let l = region (fun () -> [true; false]) in"
     " if head(l) then 1 else 0\n",
     "cannot return a value of type bool list"),
    ("float_literal_range",
     "fun f(): float = 40000.0\n", "is out of range: floats are Q16.16"),
]


def check_values(build_dir: str) -> bool:
    ok = True
    for name, want in VALUES:
        w = sim.World()
        sim.run_function(w, "__globals_init")
        sim.run_function(w, name)
        got = w.scores.get("$ret", 0)
        if got != want:
            print(f"FAIL: {name} ret={got} (want {want})")
            ok = False
        else:
            print(f"OK: {name} = {got}")
    return ok


def check_abi() -> bool:
    ok = True
    # Refs are scoreboard slots named $ref_<source name>_<N>.
    w = sim.World()
    sim.run_function(w, "sp17_ref_slot")
    slots = [k for k in w.scores if k.startswith("$ref_result_")]
    if len(slots) != 1 or w.scores[slots[0]] != 42:
        print(f"FAIL: abi ref slot: $ref_result_<N> slots={slots}")
        ok = False
    else:
        print(f"OK: abi ref slot {slots[0]} = 42")
    # Global vals initialize once (at load) and keep writes across calls.
    w = sim.World()
    sim.run_function(w, "__globals_init")
    sim.run_function(w, "sp18_global_persists")
    sim.run_function(w, "sp18_global_persists")
    got = w.scores.get("$ret", 0)
    stored = w.storage.get("mcaml:heap", {}).get("__g_sp_gv")
    if got != 12 or stored != [12, 20]:
        print(f"FAIL: abi global val persists: ret={got} storage={stored} "
              "(want 12, [12, 20] at mcaml:heap __g_sp_gv)")
        ok = False
    else:
        print("OK: abi global val persists across calls (mcaml:heap __g_sp_gv)")
    # cmd! text is emitted verbatim; an if-arm's cmd! runs only if taken.
    w = sim.World()
    sim.run_function(w, "sp24_cmd_verbatim")
    if w.say != ['a"b\\c', "taken"] or w.scores.get("$sp_cmd") != 9:
        print(f"FAIL: cmd! verbatim: say={w.say} $sp_cmd={w.scores.get('$sp_cmd')}")
        ok = False
    else:
        print("OK: cmd! verbatim (escapes decoded, guarded by its arm)")
    return ok


def check_rejects() -> bool:
    ok = True
    mcaml = os.path.join(REPO, "mcaml")
    out = tempfile.mkdtemp(prefix="mcaml_spec_reject_")
    try:
        for name, src, needle in REJECTS:
            r = subprocess.run([mcaml, "-o", out], input=src.encode(),
                               capture_output=True)
            msg = (r.stdout + r.stderr).decode()
            if r.returncode != 0 and needle in msg:
                print(f"OK: reject {name}")
            else:
                print(f"FAIL: reject {name}: rc={r.returncode}, want "
                      f"{needle!r}\n       got: {msg.strip()[:160]}")
                ok = False
    finally:
        shutil.rmtree(out, ignore_errors=True)
    return ok


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_spec"
    sim.DIR = os.path.abspath(build_dir)
    ok = check_values(build_dir)
    ok = check_abi() and ok
    ok = check_rejects() and ok
    print("SPEC PINS " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
