# cost: 4
scoreboard players set $one vars 1
execute if score $one vars matches 1 if score $one vars matches 0 run scoreboard players add $c vars 1
