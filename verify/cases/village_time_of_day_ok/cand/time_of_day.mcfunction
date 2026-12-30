scoreboard players set $ref_licm_4 vars 24000
scoreboard players operation $r0 vars = param_0 vars
execute if score $r0 vars matches 0.. run return run function mcaml:time_of_day__fast
function mcaml:time_of_day__body
