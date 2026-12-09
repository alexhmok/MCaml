# entities: 0
# @0: cost=7 ents=0 scores={"$q": 1, "$r": 0} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store success score $r vars run data modify storage mcaml:heap a[0] set value 10
execute store result score $q vars run data modify storage mcaml:heap a[0] set value 11
