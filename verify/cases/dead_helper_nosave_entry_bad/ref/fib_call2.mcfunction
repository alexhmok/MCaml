data modify storage mcaml:stk frames append value {}
execute store result storage mcaml:stk frames[-1].f0 int 1 run scoreboard players get $r1 vars
scoreboard players operation param_0 vars = $r4 vars
function mcaml:fib
execute store result score $r1 vars run data get storage mcaml:stk frames[-1].f0 1
data remove storage mcaml:stk frames[-1]
scoreboard players set $r2 vars 0
