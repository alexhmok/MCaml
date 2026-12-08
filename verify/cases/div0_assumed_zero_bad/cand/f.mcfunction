scoreboard players operation $ret vars = param_0 vars
scoreboard players operation $ret vars /= param_1 vars
execute if score param_1 vars matches 0 run scoreboard players set $ret vars 0
