scoreboard players operation $r0 vars = param_0 vars
scoreboard players set $r1 vars 1
execute store success score $r2 vars if score $r0 vars <= $r1 vars
execute unless score $r2 vars matches 1 run scoreboard players set $r1 vars 1
execute unless score $r2 vars matches 1 run scoreboard players operation $r3 vars = $r0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r3 vars -= $r1 vars
execute unless score $r2 vars matches 1 run function mcaml:fib_call1
execute unless score $r2 vars matches 1 run scoreboard players operation $r1 vars = $ret vars
execute unless score $r2 vars matches 1 run scoreboard players set $r3 vars 2
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars = $r0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars -= $r3 vars
execute unless score $r2 vars matches 1 run function mcaml:fib_call2
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars = $ret vars
execute unless score $r2 vars matches 1 run scoreboard players operation $ret vars = $r1 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $ret vars += $r4 vars
execute if score $r2 vars matches 1 run scoreboard players operation $ret vars = $r0 vars
