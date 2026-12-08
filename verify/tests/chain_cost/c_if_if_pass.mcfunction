# cost: 5
# each subcommand costs 1
scoreboard players set $one vars 1
execute if score $one vars matches 1 if score $one vars matches 1 run scoreboard players add $c vars 1
