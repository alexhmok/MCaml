scoreboard players add param_1 vars 1
execute store result storage mcaml:heap a[0] int 1 run scoreboard players get param_1 vars
return run function mcaml:q__body
