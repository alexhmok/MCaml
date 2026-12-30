# n >= 0: total + n * price
scoreboard players operation $r0 vars = param_0 vars
scoreboard players operation $r0 vars *= param_1 vars
scoreboard players operation param_2 vars += $r0 vars
scoreboard players set param_0 vars 0
scoreboard players operation $ret vars = param_2 vars
