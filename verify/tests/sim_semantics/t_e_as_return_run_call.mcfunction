# entities: 0,1,3
# @0: cost=3 ents=0 scores={"$z": 1} say=[]
# @1: cost=4 ents=1 scores={"$h": 1} say=[]
# @3: cost=4 ents=3 scores={"$h": 1} say=[]
execute as @e[tag=t] run return run function mcaml:h_ret
scoreboard players add $z vars 1
