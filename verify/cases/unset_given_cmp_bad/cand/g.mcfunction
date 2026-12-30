#! given if score X vars matches 1..
execute if score param_0 vars matches ..0 run return 0
scoreboard players operation u vars = X vars
scoreboard players operation acc vars += u vars
scoreboard players remove param_0 vars 1
return run function mcaml:g
