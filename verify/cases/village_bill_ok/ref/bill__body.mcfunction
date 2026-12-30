scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r1 vars = param_1 vars
scoreboard players operation $r2 vars = param_2 vars
execute store success score $r3 vars if score $r0 vars <= $ref_licm_5 vars
execute unless score $r3 vars matches 1 run scoreboard players operation $r4 vars = $r0 vars
execute unless score $r3 vars matches 1 run scoreboard players operation $r4 vars -= $ref_licm_6 vars
execute unless score $r3 vars matches 1 run scoreboard players operation $r0 vars = $r2 vars
execute unless score $r3 vars matches 1 run scoreboard players operation $r0 vars += $r1 vars
execute unless score $r3 vars matches 1 run scoreboard players operation param_0 vars = $r4 vars
execute unless score $r3 vars matches 1 run scoreboard players operation param_1 vars = $r1 vars
execute unless score $r3 vars matches 1 run scoreboard players operation param_2 vars = $r0 vars
execute unless score $r3 vars matches 1 run return run function mcaml:bill__body
execute if score $r3 vars matches 1 run scoreboard players operation $ret vars = $r2 vars
