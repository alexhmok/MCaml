# cost: 4
# score comparisons are subcommands too
scoreboard players set $one vars 1
execute if score $one vars = $one vars run scoreboard players add $c vars 1
