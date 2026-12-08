# cost: 3
# same for unless
scoreboard players set $one vars 1
execute unless score $one vars matches 1 run scoreboard players add $c vars 1
