# return run, plus a call whose own early return must not end the caller.
scoreboard players set $e_a vars 1
function mcaml:early_helper
scoreboard players set $e_b vars 2
execute if score param_0 vars matches ..0 run return run scoreboard players set $ret vars -1
scoreboard players set $ret vars 1
scoreboard players set $e_c vars 3
