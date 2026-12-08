scoreboard players set $r0 vars 98304
scoreboard players operation $r1 vars = $r0 vars
scoreboard players set $r2 vars 0
execute store success score $r3 vars if score $r0 vars >= $r2 vars
execute unless score $r3 vars matches 1 run scoreboard players set $ret vars 0
execute if score $r3 vars matches 1 run scoreboard players operation $ret vars = $r1 vars
scoreboard players operation $r0 vars = $ret vars
scoreboard players set $r1 vars 98304
execute store success score $r2 vars if score $r0 vars = $r1 vars
scoreboard players set $r0 vars -131072
scoreboard players operation $r1 vars = $r0 vars
scoreboard players set $r3 vars 0
execute store success score $r4 vars if score $r0 vars >= $r3 vars
execute unless score $r4 vars matches 1 run scoreboard players set $ret vars 0
execute if score $r4 vars matches 1 run scoreboard players operation $ret vars = $r1 vars
scoreboard players operation $r0 vars = $ret vars
scoreboard players set $r1 vars 0
execute store success score $r3 vars if score $r0 vars = $r1 vars
scoreboard players operation $r0 vars = $r2 vars
scoreboard players operation $r0 vars < $r3 vars
execute unless score $r0 vars matches 1 run say [FAIL] t54_relu
execute unless score $r0 vars matches 1 run scoreboard players add $fail vars 1
execute unless score $r0 vars matches 1 run scoreboard players set $ret vars 0
execute if score $r0 vars matches 1 run scoreboard players add $pass vars 1
execute if score $r0 vars matches 1 run scoreboard players set $ret vars 1
