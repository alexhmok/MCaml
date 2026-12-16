# entities: 0,1,3
# @0: cost=3 ents=0 scores={"$z": 1} say=[]
# @1: cost=2 ents=1 scores={} say=[]
# @3: cost=2 ents=3 scores={} say=[]
execute as @e[tag=t] run return 1
scoreboard players add $z vars 1
