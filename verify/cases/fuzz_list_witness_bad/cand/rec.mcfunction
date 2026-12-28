execute if score $ret vars matches ..2147483647 unless data storage mcaml:heap a[0] run function mcaml:h
execute if score param_1 vars matches 1.. run function mcaml:rec
execute if score param_1 vars matches 1.. run scoreboard players remove param_1 vars 1
scoreboard players get param_0 vars
