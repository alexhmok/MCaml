# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$y": 1} say=[]
# @1: cost=5 ents=1 scores={"$x": 1, "$y": 1} say=[]
# @3: cost=7 ents=3 scores={"$x": 3, "$y": 1} say=[]
scoreboard players set $y vars 1
execute as @e[tag=t] if score $y vars matches 1 run scoreboard players add $x vars 1
