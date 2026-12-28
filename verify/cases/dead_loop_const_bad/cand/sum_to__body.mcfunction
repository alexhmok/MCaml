execute if score param_0 vars matches ..0 run scoreboard players operation $ret vars = param_1 vars
execute if score param_0 vars matches ..0 run return 0
scoreboard players operation param_1 vars += param_0 vars
scoreboard players remove param_0 vars 1
return run function mcaml:sum_to__body
