#! like hailstone__body
#! given if score $ref_licm_7 vars matches 1 if score $ref_licm_8 vars matches 2 if score $ref_licm_9 vars matches 0 if score $ref_licm_10 vars matches 3
#! unroll hailstone__body 1
scoreboard players operation $r3 vars = param_0 vars
scoreboard players operation $r3 vars %= $ref_licm_8 vars
execute if score param_0 vars matches ..1 run return run function mcaml:hailstone__done0
execute if score $r3 vars matches 0 run scoreboard players operation param_0 vars /= $ref_licm_8 vars
execute if score $r3 vars matches 1 run scoreboard players operation param_0 vars *= $ref_licm_10 vars
execute if score $r3 vars matches 1 run scoreboard players add param_0 vars 1
scoreboard players operation $r3 vars = param_0 vars
scoreboard players operation $r3 vars %= $ref_licm_8 vars
execute if score param_0 vars matches ..1 run return run function mcaml:hailstone__done1
execute if score $r3 vars matches 0 run scoreboard players operation param_0 vars /= $ref_licm_8 vars
execute if score $r3 vars matches 1 run scoreboard players operation param_0 vars *= $ref_licm_10 vars
execute if score $r3 vars matches 1 run scoreboard players add param_0 vars 1
scoreboard players add param_1 vars 2
return run function mcaml:hailstone__fast
