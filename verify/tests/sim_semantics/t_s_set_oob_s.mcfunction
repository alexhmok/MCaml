# entities: 0
# @0: cost=5 ents=0 scores={"$r": 0} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store success score $r vars run data modify storage mcaml:heap a[5] set value 3
