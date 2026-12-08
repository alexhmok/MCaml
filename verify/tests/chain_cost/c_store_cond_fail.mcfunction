# cost: 4
# a failing terminal condition still ran
scoreboard players set $one vars 1
execute store success score $d vars if score $one vars matches 0
