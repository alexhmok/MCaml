scoreboard players operation $r0 vars = param_0 vars
scoreboard players set $r1 vars 10
execute store success score $r2 vars if score $r0 vars < $r1 vars
execute unless score $r2 vars matches 1 run scoreboard players set $r1 vars 100
execute unless score $r2 vars matches 1 run execute store success score $r3 vars if score $r0 vars < $r1 vars
execute unless score $r2 vars matches 1 unless score $r3 vars matches 1 run scoreboard players set $ret vars 4
execute unless score $r2 vars matches 1 if score $r3 vars matches 1 run scoreboard players set $ret vars 3
execute if score $r2 vars matches 1 run scoreboard players set $r1 vars 5
execute if score $r2 vars matches 1 run execute store success score $r3 vars if score $r0 vars < $r1 vars
execute if score $r2 vars matches 1 unless score $r3 vars matches 1 run scoreboard players set $ret vars 2
execute if score $r2 vars matches 1 if score $r3 vars matches 1 run scoreboard players set $ret vars 1
data modify storage mcaml:scratch cells set value []
scoreboard players set $scratch_next vars 0
data modify storage mcaml:objpool cells set value []
scoreboard players set $objpool_next vars 0
