scoreboard players set $ref_licm_5 vars 0
scoreboard players set $ref_licm_6 vars 1
scoreboard players operation $r0 vars = param_0 vars
execute if score $r0 vars matches 0.. run return run function mcaml:bill__fast
function mcaml:bill__body
