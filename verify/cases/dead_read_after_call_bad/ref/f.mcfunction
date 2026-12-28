execute if score param_0 vars matches ..0 run return 0
scoreboard players operation $r1 vars = param_0 vars
scoreboard players remove param_0 vars 1
function mcaml:f
scoreboard players set $r1 vars 7
scoreboard players operation $ret vars += $r1 vars
