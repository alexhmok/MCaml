# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$r": 5} say=[]
# @1: cost=6 ents=1 scores={"$h": 1, "$r": 0} say=[]
# @3: cost=10 ents=3 scores={"$h": 3, "$r": 0} say=[]
scoreboard players set $r vars 5
execute store success score $r vars as @e[tag=t] run function mcaml:h_fail
