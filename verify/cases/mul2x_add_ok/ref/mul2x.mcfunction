scoreboard players operation $r0 vars = param_0 vars
scoreboard players set $r1 vars 2
scoreboard players operation $ret vars = $r0 vars
scoreboard players operation $ret vars *= $r1 vars
data modify storage mcaml:scratch cells set value []
scoreboard players set $scratch_next vars 0
data modify storage mcaml:objpool cells set value []
scoreboard players set $objpool_next vars 0
