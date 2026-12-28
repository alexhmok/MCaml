execute if score param_0 vars matches 1 run scoreboard players set $r1 vars 1
execute unless score param_0 vars matches 1 run scoreboard players set $r1 vars 0
scoreboard players set $ret vars 0
execute if score $r1 vars matches 1 run scoreboard players set $ret vars 1
