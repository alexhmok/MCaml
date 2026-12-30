#! like f__body
#! given if score $ref_licm_0 vars matches 3
#! unroll f__body 2
execute if score param_0 vars matches ..0 run return run scoreboard players operation $ret vars = param_1 vars
scoreboard players add param_1 vars 3
scoreboard players remove param_0 vars 1
execute if score param_0 vars matches ..0 run return run scoreboard players operation $ret vars = param_1 vars
scoreboard players add param_1 vars 3
scoreboard players remove param_0 vars 1
return run function mcaml:f__fast
