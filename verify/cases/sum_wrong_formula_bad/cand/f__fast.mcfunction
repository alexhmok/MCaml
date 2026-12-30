scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r0 vars *= $ref_licm_0 vars
scoreboard players add $r0 vars 3
scoreboard players operation param_1 vars += $r0 vars
scoreboard players set param_0 vars 0
scoreboard players operation $ret vars = param_1 vars
