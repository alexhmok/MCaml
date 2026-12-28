scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r1 vars = param_1 vars
execute store success score $r2 vars if score $r0 vars <= $ref_licm_0 vars
execute if score $r2 vars matches 1 run scoreboard players operation $ret vars = $r1 vars
execute if score $r2 vars matches 1 run return 0
scoreboard players operation $r3 vars = $r0 vars
scoreboard players operation $r3 vars -= $ref_licm_1 vars
scoreboard players operation $r4 vars = $r1 vars
scoreboard players operation $r4 vars += $r0 vars
scoreboard players operation param_0 vars = $r3 vars
scoreboard players operation param_1 vars = $r4 vars
return run function mcaml:sum_to__body
