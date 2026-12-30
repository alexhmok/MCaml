# 0 <= level <= 1000: acc + level * (5 * level + 45) / 2
scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r0 vars *= $ref_licm_2 vars
scoreboard players add $r0 vars 45
scoreboard players operation $r0 vars *= param_0 vars
scoreboard players set $r1 vars 2
scoreboard players operation $r0 vars /= $r1 vars
scoreboard players operation param_1 vars += $r0 vars
scoreboard players set param_0 vars 0
scoreboard players operation $ret vars = param_1 vars
