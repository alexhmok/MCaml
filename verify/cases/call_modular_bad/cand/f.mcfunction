scoreboard players operation $r0 vars = param_0 vars
scoreboard players add $r0 vars 3
function mcaml:g
scoreboard players operation $ret vars += $r0 vars
