scoreboard players set $r0 vars 1
execute store result storage mcaml:tmp args.idx int 1 run scoreboard players get $r0 vars
function mcaml:scratch_get with storage mcaml:tmp args
scoreboard players operation $ret vars = $arr_result vars
