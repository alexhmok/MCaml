scoreboard players operation $r0 vars = param_0 vars
scoreboard players set $r1 vars 0
execute if score $r0 vars matches 1 run scoreboard players set $r1 vars 1
scoreboard players operation $ret vars = $r1 vars
