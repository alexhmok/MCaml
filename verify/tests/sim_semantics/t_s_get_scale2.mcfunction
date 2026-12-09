# entities: 0
# @0: cost=7 ents=0 scores={"$q": 10, "$r": 40} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store result score $r vars run data get storage mcaml:heap a[1] 2
execute store result score $q vars run data get storage mcaml:heap a[1] 0.5
