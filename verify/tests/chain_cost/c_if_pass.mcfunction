# cost: 4
# a passing condition costs 1, the terminal 1
scoreboard players set $one vars 1
execute if score $one vars matches 1 run scoreboard players add $c vars 1
