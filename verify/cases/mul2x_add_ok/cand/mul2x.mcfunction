scoreboard players operation $ret vars = param_0 vars
scoreboard players operation $ret vars += $ret vars
data modify storage mcaml:scratch cells set value []
scoreboard players set $scratch_next vars 0
data modify storage mcaml:objpool cells set value []
scoreboard players set $objpool_next vars 0
