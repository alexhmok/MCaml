#! like m__body
#! given if score $ref_licm_0 vars matches 3
execute if score param_1 vars matches 1000000.. run return 0
say tick
scoreboard players add param_1 vars 4
say tock
return run function mcaml:m__fast
