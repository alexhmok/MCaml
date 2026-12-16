# entities: 0
# @0: cost=5 ents=0 scores={"$r": 0} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store result score $r vars run data get storage mcaml:heap a[0][0] 1
