# KNOWN sim.py DIVERGENCE (found by diff_sim.py, 2026-12-07).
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
