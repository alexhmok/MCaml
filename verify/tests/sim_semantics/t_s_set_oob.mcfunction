# entities: 0
# @0: cost=10 ents=0 scores={"$a0": 10, "$a1": 20, "$len": 2, "$r": 5} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data modify storage mcaml:heap a[5] set value 3
execute store result score $len vars run data get storage mcaml:heap a
execute store result score $a0 vars run data get storage mcaml:heap a[0] 1
execute store result score $a1 vars run data get storage mcaml:heap a[1] 1
