# entities: 0,1,3
# @0: cost=5 ents=0 scores={"$r": 0} say=[]
# @1: cost=6 ents=1 scores={"$r": 1, "$x": 1} say=[]
# @3: cost=8 ents=3 scores={"$r": 3, "$x": 3} say=[]
execute store result storage mcaml:heap v int 1 as @e[tag=t] run scoreboard players add $x vars 1
execute store result score $r vars run data get storage mcaml:heap v 1
