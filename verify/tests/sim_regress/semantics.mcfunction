# Regression file for six sim.py bugs found by diff_sim.py and fixed
# 2026-12-07 against the decompiled 26.3 server. Each block below was a
# Lean-vs-sim divergence; sim.py and the Lean model now agree on all of them.
#
# sim.py only parses `if score X vars matches N` when more text follows on
# the line, so a TERMINAL matches-condition is silently dropped and
# `store success` records 1 regardless of the value. The Lean model gives 0
# when the value does not match (vanilla behaviour). MCaml's codegen never
# emits this form today; hand-written / LLM candidates may.
execute store success score $c_m0 vars if score param_0 vars matches 0
execute store success score $c_lo vars if score param_0 vars matches 10..
#
# Bounded range `matches a..b`: sim.py's condition evaluator only handles
# `N`, `N..` and `..N`, so `a..b` is always false there.
scoreboard players set $c_rng vars 0
execute if score param_0 vars matches 1..5 run scoreboard players set $c_rng vars 1
#
# `store result` of a terminal `if score` (no run): sim.py stores 0; the Lean
# model stores 1 (UNVERIFIED in-game, see verify/README.md).
execute store result score $c_sr vars if score param_0 vars = param_0 vars
#
# Division / modulo by zero: vanilla THROWS (`arguments.operation.div0`,
# decompiled 26.3 OperationArgument) and leaves the target unchanged, so
# `a / 0` evaluates to `a`. sim.py writes 0.
scoreboard players operation $c_d0 vars = param_0 vars
scoreboard players set $c_zero vars 0
scoreboard players operation $c_d0 vars /= $c_zero vars
scoreboard players operation $c_m0z vars = param_0 vars
scoreboard players operation $c_m0z vars %= $c_zero vars
#
# A store gated by a failing INTERMEDIATE condition never fires (vanilla:
# BuildContexts yields no sources, no callback); sim.py stores 0.
scoreboard players set $c_gs vars 5
execute store success score $c_gs vars if score param_0 vars matches 1 if score param_0 vars matches 1..
