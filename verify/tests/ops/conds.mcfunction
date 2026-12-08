# Comparisons, ranges, store success/result, guarded say.
# (Terminal `… if score X vars matches N` with no `run` lives in
# tests/sim_divergent/: sim.py mis-parses it, see verify/README.md.)
execute store success score $c_eq vars if score param_0 vars = param_1 vars
execute store success score $c_lt vars if score param_0 vars < param_1 vars
execute store success score $c_le vars if score param_0 vars <= param_1 vars
execute store success score $c_gt vars if score param_0 vars > param_1 vars
execute store success score $c_ge vars if score param_0 vars >= param_1 vars
scoreboard players set $c_m0 vars 0
execute if score param_0 vars matches 0 run scoreboard players set $c_m0 vars 1
scoreboard players set $c_lo vars 0
execute if score param_0 vars matches 10.. run scoreboard players set $c_lo vars 1
scoreboard players set $c_hi vars 0
execute if score param_0 vars matches ..-10 run scoreboard players set $c_hi vars 1
scoreboard players set $c_un vars 5
execute unless score param_0 vars matches 0 unless score param_1 vars matches 0 run scoreboard players set $c_un vars 6
execute store result score $c_res vars run scoreboard players get param_1 vars
execute if score param_0 vars < param_1 vars run say lt
execute if score param_0 vars >= param_1 vars run say ge
