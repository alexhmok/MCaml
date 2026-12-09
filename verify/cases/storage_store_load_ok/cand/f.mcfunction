execute store result storage mcaml:scratch cells[0] int 1 run scoreboard players get param_0 vars
execute if data storage mcaml:scratch cells[0] run scoreboard players operation $ret vars = param_0 vars
execute unless data storage mcaml:scratch cells[0] run scoreboard players set $ret vars 0
