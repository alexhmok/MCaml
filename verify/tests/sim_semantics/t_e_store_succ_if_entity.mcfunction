# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$r": 0} say=[]
# @1: cost=4 ents=1 scores={"$r": 1} say=[]
# @3: cost=4 ents=3 scores={"$r": 1} say=[]
scoreboard players set $r vars 5
execute store success score $r vars if entity @e[tag=t]
