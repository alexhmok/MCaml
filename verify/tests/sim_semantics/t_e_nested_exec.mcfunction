# entities: 0,1,3
# @0: cost=3 ents=0 scores={} say=[]
# @1: cost=4 ents=1 scores={"$x": 1} say=[]
# @3: cost=12 ents=3 scores={"$x": 9} say=[]
execute as @e[tag=t] run execute as @e[tag=t] run scoreboard players add $x vars 1
