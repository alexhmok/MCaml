# cost: 4
# terminal condition (no run) costs 1 when reached
scoreboard players set $one vars 1
execute store success score $d vars if score $one vars matches 1
