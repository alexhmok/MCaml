# entities: 0,1,3
# @0: cost=5 ents=0 scores={"$r": 5, "$y": 1} say=[]
# @1: cost=6 ents=1 scores={"$r": 1, "$y": 1} say=[]
# @3: cost=8 ents=3 scores={"$r": 1, "$y": 1} say=[]
scoreboard players set $r vars 5
scoreboard players set $y vars 1
execute store result score $r vars as @e[tag=t] if score $y vars matches 1
