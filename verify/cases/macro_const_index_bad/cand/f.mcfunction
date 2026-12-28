scoreboard players set $r0 vars 1
execute store result score $arr_result vars run data get storage mcaml:scratch cells[0] 1
scoreboard players operation $ret vars = $arr_result vars
