execute if score X vars matches ..0 run scoreboard players set flag vars 1
scoreboard players operation $r0 vars = param_0 vars
execute if score $r0 vars matches ..0 run scoreboard players operation $ret vars = param_1 vars
execute if score $r0 vars matches ..0 run return 0
scoreboard players remove param_0 vars 1
return run function mcaml:g
