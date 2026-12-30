execute if score X vars matches ..0 run scoreboard players set flag vars 1
execute if score param_0 vars matches ..0 run return 0
scoreboard players remove param_0 vars 1
return run function mcaml:g
