# entities: 0
# @0: cost=6 ents=0 scores={"$r": 0, "$z": 1} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store result score $r vars run data get storage mcaml:heap a[5] 1
scoreboard players add $z vars 1
