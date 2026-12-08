scoreboard players set $ret vars 4
execute if score param_0 vars matches ..99 run scoreboard players set $ret vars 3
execute if score param_0 vars matches ..10 run scoreboard players set $ret vars 2
execute if score param_0 vars matches ..4 run scoreboard players set $ret vars 1
data modify storage mcaml:scratch cells set value []
scoreboard players set $scratch_next vars 0
data modify storage mcaml:objpool cells set value []
scoreboard players set $objpool_next vars 0
