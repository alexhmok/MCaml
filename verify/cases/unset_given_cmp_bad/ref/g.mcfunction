execute if score param_0 vars matches ..0 run return 0
scoreboard players set u vars 1
scoreboard players operation u vars > X vars
scoreboard players operation acc vars += u vars
scoreboard players remove param_0 vars 1
return run function mcaml:g
