# entities: 0
# @0: cost=8 ents=0 scores={"$q": 1, "$r": 0} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data modify storage mcaml:heap x set value 1
execute store success score $r vars run data modify storage mcaml:heap x set from storage mcaml:heap a[5]
execute store result score $q vars run data get storage mcaml:heap x 1
