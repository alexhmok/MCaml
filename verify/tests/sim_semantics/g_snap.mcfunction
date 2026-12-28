execute store result storage mcaml:tmp a.v int 1 run scoreboard players set $x vars 9
$scoreboard players set $r vars $(v)
execute store result score $s vars run data get storage mcaml:tmp a.v 1
