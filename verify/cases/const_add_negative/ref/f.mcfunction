scoreboard players set $r0 vars -1
scoreboard players operation $r0 vars += $r0 vars
scoreboard players operation $ret vars = $r0 vars
