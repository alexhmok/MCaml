# entities: 0,1,3
# @0: cost=5 ents=0 scores={"$r": 5, "$z": 1} say=[]
# @1: cost=6 ents=1 scores={"$r": 0, "$z": 1} say=[]
# @3: cost=8 ents=3 scores={"$r": 0, "$z": 1} say=[]
scoreboard players set $r vars 5
execute store success score $r vars as @e[tag=t] run scoreboard players get $unset vars
scoreboard players add $z vars 1
