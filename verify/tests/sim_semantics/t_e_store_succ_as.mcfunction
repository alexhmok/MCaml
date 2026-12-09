# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$r": 5} say=[]
# @1: cost=5 ents=1 scores={"$r": 1, "$x": 1} say=[]
# @3: cost=7 ents=3 scores={"$r": 1, "$x": 3} say=[]
scoreboard players set $r vars 5
execute store success score $r vars as @e[tag=t] run scoreboard players add $x vars 1
