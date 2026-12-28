execute store success score $ref_a vars unless score $r2 vars matches 3 if score $r2 vars matches 0 run scoreboard players remove param_1 vars 1
execute if score $r2 vars > $r0 vars unless score $r0 vars matches -2147483648 run return 256
$execute store result score $r1 vars run data get storage mcaml:heap a[$(i)] 1
