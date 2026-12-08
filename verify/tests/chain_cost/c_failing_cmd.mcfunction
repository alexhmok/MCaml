# cost: 4
# a command that fails (/= by zero) still costs 1
scoreboard players set $one vars 1
scoreboard players set $zero vars 0
scoreboard players operation $one vars /= $zero vars
