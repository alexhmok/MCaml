scoreboard players set $ref_licm_0 vars 0
scoreboard players set $ref_licm_1 vars 1
scoreboard players set $ref_licm_2 vars 5
scoreboard players set $ref_licm_3 vars 20
scoreboard players operation $r0 vars = param_0 vars
execute if score $r0 vars matches 0..1000 run return run function mcaml:xp_for__fast
function mcaml:xp_for__body
