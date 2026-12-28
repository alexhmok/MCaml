scoreboard players set $r1 vars 7
execute if score param_0 vars matches ..0 run return 0
scoreboard players remove param_0 vars 1
function mcaml:f
scoreboard players operation $ret vars += $r1 vars
scoreboard players set $r1 vars 3
