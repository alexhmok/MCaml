scoreboard players set $ret vars 1
scoreboard players operation $ret vars > param_0 vars
data modify storage mcaml:scratch cells set value []
scoreboard players set $scratch_next vars 0
data modify storage mcaml:objpool cells set value []
scoreboard players set $objpool_next vars 0
