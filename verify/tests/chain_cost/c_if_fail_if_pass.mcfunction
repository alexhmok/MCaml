# cost: 4
# every subcommand costs 1 even after an earlier one failed
scoreboard players set $one vars 1
execute if score $one vars matches 0 if score $one vars matches 1 run scoreboard players add $c vars 1
