# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$r": 0} say=[]
# @1: cost=5 ents=0 scores={"$r": 0} say=[]
# @3: cost=7 ents=0 scores={"$r": 0} say=[]
execute as @e[tag=t] run kill @s
execute store result score $r vars if entity @e[tag=t]
