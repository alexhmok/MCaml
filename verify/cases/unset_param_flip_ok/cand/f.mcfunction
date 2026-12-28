scoreboard players set $ret vars 0
execute if score param_0 vars matches ..0 run scoreboard players set $ret vars 1
execute if score param_0 vars matches 2.. run scoreboard players set $ret vars 1
