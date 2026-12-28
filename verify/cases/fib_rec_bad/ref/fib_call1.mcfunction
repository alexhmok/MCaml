execute unless data storage mcaml:stk frames run data modify storage mcaml:stk frames set value []
data modify storage mcaml:stk frames append value {}
execute store result storage mcaml:stk frames[-1].f0 int 1 run scoreboard players get $r0 vars
execute store result storage mcaml:stk frames[-1].f1 int 1 run scoreboard players get $r2 vars
scoreboard players operation param_0 vars = $r3 vars
function mcaml:fib
execute store result score $r0 vars run data get storage mcaml:stk frames[-1].f0 1
execute store result score $r2 vars run data get storage mcaml:stk frames[-1].f1 1
data remove storage mcaml:stk frames[-1]
