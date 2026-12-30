execute if score n vars matches ..0 run return 0
execute unless score X vars matches ..0 run function mcaml:g
scoreboard players remove n vars 1
return run function mcaml:h
