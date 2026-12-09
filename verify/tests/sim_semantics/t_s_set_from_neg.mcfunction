# entities: 0
# @0: cost=6 ents=0 scores={"$q": 20, "$r": 5} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data modify storage mcaml:heap x set from storage mcaml:heap a[-1]
execute store result score $q vars run data get storage mcaml:heap x 1
