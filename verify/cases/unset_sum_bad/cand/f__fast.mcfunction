scoreboard players operation v vars = X vars
scoreboard players set $r1 vars 1
scoreboard players operation v vars < $r1 vars
scoreboard players set $r1 vars 0
scoreboard players operation v vars > $r1 vars
execute if score v vars matches 0 run scoreboard players set flag vars 1
scoreboard players set param_0 vars 0
scoreboard players operation $ret vars = param_1 vars
scoreboard players add X vars 0
scoreboard players set v vars 7
