# entities: 0
# @0: cost=11 ents=0 scores={"$a0": 10, "$a1": 0, "$len": 1, "$r": 1} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store result score $r vars run data remove storage mcaml:heap a[-1]
execute store result score $len vars run data get storage mcaml:heap a
execute store result score $a0 vars run data get storage mcaml:heap a[0] 1
execute store result score $a1 vars run data get storage mcaml:heap a[1] 1
