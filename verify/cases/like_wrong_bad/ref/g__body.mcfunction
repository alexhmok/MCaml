scoreboard players operation $r0 vars = param_0 vars
execute if score param_0 vars matches ..0 run return run scoreboard players operation $ret vars = param_1 vars
scoreboard players operation param_1 vars -= $ref_licm_0 vars
scoreboard players remove param_0 vars 1
return run function mcaml:g__body
