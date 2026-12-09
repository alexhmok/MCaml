# entities: 0,1,3
# @0: cost=3 ents=0 scores={"$z": 1} say=[]
# @1: cost=3 ents=1 scores={"$x": 1} say=[]
# @3: cost=3 ents=3 scores={"$x": 1} say=[]
execute as @e[tag=t] run return run scoreboard players add $x vars 1
scoreboard players add $z vars 1
