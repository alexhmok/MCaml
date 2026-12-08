# entities: 0,1,3
# @0: cost=3 ents=0 scores={} say=[]
# @1: cost=4 ents=1 scores={"$r": 1, "$x": 1} say=[]
# @3: cost=6 ents=3 scores={"$r": 3, "$x": 3} say=[]
execute store result score $r vars as @e[tag=t] run scoreboard players add $x vars 1
