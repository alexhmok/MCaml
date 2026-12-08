# cost: 3
# a failing guard costs 1 (the subcommand); the terminal is not reached
scoreboard players set $one vars 1
execute if score $one vars matches 0 run scoreboard players add $c vars 1
