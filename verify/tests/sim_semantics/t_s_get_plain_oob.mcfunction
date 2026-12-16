# entities: 0
# @0: cost=5 ents=0 scores={"$r": 5, "$z": 1} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data get storage mcaml:heap a[5] 1
scoreboard players add $z vars 1
