# entities: 0,1,3
# @0: cost=3 ents=0 scores={} say=[]
# @1: cost=3 ents=1 scores={} say=[]
# @3: cost=3 ents=3 scores={} say=[]
execute if score $y vars matches 1 as @e[tag=t] run scoreboard players add $x vars 1
