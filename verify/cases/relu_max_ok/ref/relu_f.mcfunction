scoreboard players operation $r0 vars = param_0 vars
scoreboard players set $r1 vars 0
execute store success score $r2 vars if score $r0 vars >= $r1 vars
execute unless score $r2 vars matches 1 run scoreboard players set $ret vars 0
execute if score $r2 vars matches 1 run scoreboard players operation $ret vars = $r0 vars
data modify storage mcaml:scratch cells set value []
scoreboard players set $scratch_next vars 0
data modify storage mcaml:objpool cells set value []
scoreboard players set $objpool_next vars 0
