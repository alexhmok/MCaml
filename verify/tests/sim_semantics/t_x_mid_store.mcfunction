# entities: 0
# @0: cost=18 ents=0 scores={"$a": 2, "$b": -3, "$c": 2, "$l0": -1, "$s": 0, "$t": 0} say=[]
data modify storage mcaml:heap l set value [10, 20, 30]
scoreboard players set $a vars 2
scoreboard players set $c vars 0
scoreboard players set $b vars -3
execute unless score $c vars < $b vars store result storage mcaml:heap l[5] int 0.5 unless score $a vars matches ..0 run scoreboard players operation $c vars += $a vars
execute if score $a vars > $b vars store result storage mcaml:heap l[0] byte 0.5 run scoreboard players get $b vars
execute store result score $l0 vars run data get storage mcaml:heap l[0] 1
execute if score $a vars matches 2 store success score $s vars store result score $t vars run scoreboard players get $unset vars
