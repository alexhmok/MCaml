execute if score param_0 vars <= $ref_licm_0 vars run scoreboard players operation $ret vars = param_1 vars
execute if score param_0 vars <= $ref_licm_0 vars run return 0
scoreboard players operation param_1 vars += param_0 vars
scoreboard players operation param_0 vars -= $ref_licm_1 vars
return run function mcaml:sum_to__body
