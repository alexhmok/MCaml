# verify/ — formal equivalence checking for `.mcfunction` output

A Lean 4 model of the `.mcfunction` commands MCaml emits, plus a checker that
proves (or refutes) that a candidate implementation of a function is
observably equivalent to the compiler's reference output. This is stage 0/1
of the LLM-superoptimizer plan: the candidate can come from anywhere (a human,
an LLM); acceptance only ever comes from a kernel-checked Lean proof.

## Build

```
cd verify
~/.elan/bin/lake build            # library Mcf + executable mcverify
```

Toolchain: Lean 4.36.0 (pinned in `lean-toolchain`), no Mathlib.

## Use

Compile the reference WITHOUT the tick passes (the model has no `schedule`):

```
MCAML_NO_TICK_SPLIT=1 MCAML_NO_TICK_GUARD=1 ./mcaml -o /tmp/ref < prog.mcaml
```

Put the candidate's file(s) in another directory (it overlays the reference
directory, so a candidate may replace just one function), then:

```
python3 verify/mcequiv.py check /tmp/ref /tmp/cand FN        # JSON verdict
python3 verify/mcequiv.py cases                              # hand-written suite
python3 verify/diff_sim.py /tmp/ref                          # Lean model vs sim.py
```

Verdicts: `proved`, `refuted` (counterexample confirmed by running both
sides), `unconfirmed` (solver counterexample that concrete execution does not
reproduce: a modelling problem, never a rejection), `timeout` (escalate),
`effects_mismatch`, `unsupported`, `error`.

## What is proved

`mcverify gen` writes a Lean file whose final theorem is

```lean
theorem verified : Verified refFiles candFiles "FN"
```

where `refFiles`/`candFiles` are the literal texts of every file each side
reaches. `Verified` (Mcf/Equiv.lean) says: parsing+resolving those texts
yields ASTs `ref`, `cand` and a shared slot table such that for every
initial scoreboard state satisfying the precondition,

* every **observable** slot ends with the same value, and
* the **effect log** (`say …`, literal storage writes) is identical: same
  texts, same order, equivalent path conditions.

Observable = every slot either side mentions except the scratch set
`$r<N>`, `$arr_result`, `$arr_set_val`, `$fmul_t`, `$code`, `$apply_arg_*`
(dead at function exit by MCaml's runtime conventions). `param_N` is
observable (conservative). Precondition: `$c256 = 256`.

### How the proof is found (Mcf/SymExec.lean)

`mc_symexec` executes both programs one command at a time and `generalize`s
every new slot value into a fresh variable with its defining equation
(SSA form). `bv_decide` then decides the resulting bit-vector problem and
either produces a certificate-checked proof or a counterexample. Unfolding
everything with one `simp` call instead was exponential (guarded writes
duplicate terms): 25 commands exhausted memory; step-wise it takes ~1 s.

### Trusted base

* the Lean kernel;
* `Mcf/Sem.lean` — the semantics (THE thing to validate against the game);
* `Mcf/Parse.lean` + `native_decide`: the generated file checks
  `resolvePair refFiles candFiles FN = .ok (ref, cand, names)` with
  `native_decide`, which trusts Lean's compiler (`#print axioms verified`
  lists the `native_decide` axioms). Replacing it with kernel `decide` is a
  possible hardening step.

Not trusted: `Mcf/Print.lean`, `mcverify`'s generator, `mcequiv.py`,
`mc_symexec` (all of their output is re-checked).

## Stage-1 subset

`scoreboard players set/add/remove/get/operation` (all operators incl.
`><`), `execute` with `if|unless score … matches <range>`,
`if|unless score A <cmp> B`, `store result|success score`, `run`;
`return <n>`, `return run <cmd>`; `function mcaml:<f>` (inlined; recursion
rejected); `say`; literal storage writes as opaque effects. Only the `vars`
objective.

Not yet: storage reads (`data get`, frame save/restore helpers), macros
(`$…` lines, `with storage`), recursion/loops, `schedule`. On the four main
test suites ~84 of ~460 functions fall inside the subset; calls through
`_callN` save/restore helpers and the array macro getters are the next
coverage targets.

## Semantics edge cases

Measured in-game: floor `/=` and `%=` (2026-07-07), int32 wraparound.

UNVERIFIED (modelled to agree with sim.py; pin in-game before trusting a
rewrite that depends on them):

* `x /= 0` and `x %= 0` give 0. Vanilla may instead fail the command and
  leave `x` unchanged.
* `execute store … <failing condition>` stores 0 (both modes).
* `execute store result … if score …` (terminal condition, no `run`)
  stores 1. **sim.py stores 0** (see below).

## Known sim.py divergences (found by diff_sim.py)

All three are latent for current codegen (it never emits these forms) but
matter for hand-written / LLM candidates; `tests/sim_divergent/` reproduces
them:

1. Terminal `execute … if score X vars matches N` (no `run`) is not parsed by
   sim.py: the condition is dropped, so `store success` records 1 always.
2. Bounded `matches a..b` is always false in sim.py.
3. `store result` of a terminal `if score` condition: sim.py 0, Lean 1
   (vanilla believed 1, unverified).

sim.py also lacks `><` (swap).

## Results so far

* `mcequiv.py cases`: 13/13 as expected — e.g. relu as `max(0,x)` (2 commands
  vs 5), `classify3` as `matches` ranges (4 vs 11), `x%2 = x-(x/2)*2` under
  floor semantics, `$c256` precondition, hand-inlined call, early `return
  run`; refutations with concrete witnesses (`classify3` off-by-one at 10,
  `x % -2` at -1, wrong relu at -1, swapped `say` order).
* `diff_sim.py`: 84 compiled functions × 40 trials and the operator edge-case
  files in `tests/ops/` × 400 trials agree with sim.py, except the three
  divergences above.
* Known stage-3 case: `a % b = a - (a/b)*b` for SYMBOLIC `b ≠ 0` times out
  in `bv_decide` even at 300 s (multiply/divide bit-blasting); needs a lemma,
  not brute force.
