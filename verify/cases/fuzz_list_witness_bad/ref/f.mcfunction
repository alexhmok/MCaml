execute unless score param_0 vars matches 1.. run say z
scoreboard players operation $r1 vars /= param_0 vars
execute unless data storage mcaml:objpool cells[-2].h run data remove storage mcaml:objpool cells[3]
