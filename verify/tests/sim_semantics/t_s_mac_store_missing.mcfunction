# entities: 0
# @0: cost=6 ents=0 scores={"$r": 0, "$z": 1} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data remove storage mcaml:tmp args
execute store result score $r vars run function mcaml:g_mac with storage mcaml:tmp args
scoreboard players add $z vars 1
