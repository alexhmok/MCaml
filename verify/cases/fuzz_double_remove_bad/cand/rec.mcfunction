scoreboard players set $ret vars 3
execute unless score $ref_a vars < $ret vars unless score $r2 vars matches -7 run say y
scoreboard players operation $r2 vars = $ref_a vars
return 0
execute if score param_1 vars matches 1.. run scoreboard players remove param_1 vars 1
execute if score param_1 vars matches 1.. run function mcaml:rec
data get storage mcaml:heap a[2] 1
