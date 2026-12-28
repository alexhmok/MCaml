scoreboard players set $ret vars 0
execute if score $init vars matches 0.. run scoreboard players set $ret vars 1
execute if score $init vars matches ..-1 run scoreboard players set $ret vars 1
