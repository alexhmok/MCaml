# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$r": 0, "$x": 1} say=[]
# @1: cost=4 ents=0 scores={"$r": 1, "$x": 1} say=[]
# @3: cost=4 ents=0 scores={"$r": 3, "$x": 1} say=[]
execute store result score $r vars run kill @e[tag=t]
scoreboard players add $x vars 1
