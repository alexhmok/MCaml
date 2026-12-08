# cost: 5
scoreboard players set $one vars 1
execute if score $one vars matches 1 run return run function mcaml:h_one
scoreboard players add $c vars 1
