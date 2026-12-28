execute unless score $r2 vars > $r2 vars if score $ref_a vars matches 5 run data modify storage mcaml:heap a append value 2147483647
execute if score $r0 vars < $r2 vars run scoreboard players add $r1 vars 5
scoreboard players operation param_0 vars >< $r2 vars
