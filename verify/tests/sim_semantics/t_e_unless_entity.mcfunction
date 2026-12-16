# entities: 0,1,3
# @0: cost=3 ents=0 scores={"$x": 1} say=[]
# @1: cost=2 ents=1 scores={} say=[]
# @3: cost=2 ents=3 scores={} say=[]
execute unless entity @e[tag=t] run scoreboard players add $x vars 1
