# entities: 0,1,3
# @0: cost=2 ents=0 scores={} say=[]
# @1: cost=2 ents=1 scores={} say=[]
# @3: cost=3 ents=3 scores={"$x": 1} say=[]
execute as @e[type=minecraft:marker,tag=m1] run scoreboard players add $x vars 1
