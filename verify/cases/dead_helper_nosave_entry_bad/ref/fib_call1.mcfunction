data modify storage mcaml:stk frames append value {}
execute store result storage mcaml:stk frames[-1].f0 int 1 run scoreboard players get $r0 vars
scoreboard players operation param_0 vars = $r3 vars
function mcaml:fib
execute store result score $r0 vars run data get storage mcaml:stk frames[-1].f0 1
data remove storage mcaml:stk frames[-1]
scoreboard players set $r2 vars 0
