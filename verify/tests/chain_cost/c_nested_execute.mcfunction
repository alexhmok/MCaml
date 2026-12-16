# cost: 4
# `run execute` flattens into one chain: both subcommands cost even when the outer fails
scoreboard players set $one vars 1
execute if score $one vars matches 0 run execute if score $one vars matches 1 run scoreboard players add $c vars 1
