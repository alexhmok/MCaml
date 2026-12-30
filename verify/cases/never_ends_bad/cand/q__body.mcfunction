execute if score param_0 vars matches 0 run return 0
execute if score param_0 vars matches 1.. run scoreboard players remove param_0 vars 1
return run function mcaml:q__body
