scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r1 vars = param_1 vars
execute store success score $r2 vars if score $r0 vars <= $ref_licm_7 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r3 vars = $r0 vars
execute unless score $r2 vars matches 1 run scoreboard players operation $r3 vars %= $ref_licm_8 vars
execute unless score $r2 vars matches 1 run execute store success score $r4 vars if score $r3 vars = $ref_licm_9 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r3 vars = $ref_licm_10 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r3 vars *= $r0 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r5 vars = $r3 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r5 vars += $ref_licm_7 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r3 vars = $ref_licm_7 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r6 vars = $r1 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation $r6 vars += $r3 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation param_0 vars = $r5 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run scoreboard players operation param_1 vars = $r6 vars
execute unless score $r2 vars matches 1 unless score $r4 vars matches 1 run return run function mcaml:hailstone__body
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run scoreboard players operation $r5 vars = $r0 vars
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run scoreboard players operation $r5 vars /= $ref_licm_8 vars
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run scoreboard players operation $r0 vars = $r1 vars
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run scoreboard players operation $r0 vars += $ref_licm_7 vars
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run scoreboard players operation param_0 vars = $r5 vars
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run scoreboard players operation param_1 vars = $r0 vars
execute unless score $r2 vars matches 1 if score $r4 vars matches 1 run return run function mcaml:hailstone__body
execute if score $r2 vars matches 1 run scoreboard players operation $ret vars = $r1 vars
