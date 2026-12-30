scoreboard players operation $r0 vars = param_0 vars
execute store success score $r1 vars if score $r0 vars < $ref_licm_4 vars
execute unless score $r1 vars matches 1 run scoreboard players operation $r2 vars = $r0 vars
execute unless score $r1 vars matches 1 run scoreboard players operation $r2 vars -= $ref_licm_4 vars
execute unless score $r1 vars matches 1 run scoreboard players operation param_0 vars = $r2 vars
execute unless score $r1 vars matches 1 run return run function mcaml:time_of_day__body
execute if score $r1 vars matches 1 run scoreboard players operation $ret vars = $r0 vars
