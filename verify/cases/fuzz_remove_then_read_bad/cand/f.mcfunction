execute if data storage mcaml:objpool cells[0].t store success score param_1 vars if data storage mcaml:objpool cells[-2].t run scoreboard players get $r0 vars
execute unless score param_0 vars matches 1.. run data remove storage mcaml:heap a[2]
execute unless score param_0 vars matches 1.. run data remove storage mcaml:heap a[2]
execute unless score $ret vars matches -2147483648.. if score $r1 vars matches -2147483648 run data modify storage mcaml:heap a append value 2147483647
