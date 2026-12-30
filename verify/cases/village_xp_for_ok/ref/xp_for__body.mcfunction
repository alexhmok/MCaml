scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r1 vars = param_1 vars
execute store success score $r2 vars if score $r0 vars <= $ref_licm_0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r3 vars = $r0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r3 vars -= $ref_licm_1 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars = $r0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars *= $ref_licm_2 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r0 vars = $r1 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r0 vars += $r4 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars = $r0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r4 vars += $ref_licm_3 vars
execute unless score $r2 vars matches 1 run scoreboard players operation param_0 vars = $r3 vars
execute unless score $r2 vars matches 1 run scoreboard players operation param_1 vars = $r4 vars
execute unless score $r2 vars matches 1 run return run function mcaml:xp_for__body
execute if score $r2 vars matches 1 run scoreboard players operation $ret vars = $r1 vars
