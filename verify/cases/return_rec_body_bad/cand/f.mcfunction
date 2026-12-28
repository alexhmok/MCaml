execute if score param_0 vars matches 1.. run scoreboard players remove param_0 vars 1
execute if score param_0 vars matches 1.. run return run function mcaml:f
scoreboard players set $ret vars 3
return 1
