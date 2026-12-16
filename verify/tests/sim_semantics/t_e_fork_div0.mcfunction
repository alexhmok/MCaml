# entities: 0,1,3
# @0: cost=5 ents=0 scores={"$a": 9, "$b": 0, "$z": 1} say=[]
# @1: cost=6 ents=1 scores={"$a": 9, "$b": 0, "$z": 1} say=[]
# @3: cost=8 ents=3 scores={"$a": 9, "$b": 0, "$z": 1} say=[]
scoreboard players set $a vars 9
scoreboard players set $b vars 0
execute as @e[tag=t] run scoreboard players operation $a vars /= $b vars
scoreboard players add $z vars 1
