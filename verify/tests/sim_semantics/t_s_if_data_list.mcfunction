# entities: 0
# @0: cost=7 ents=0 scores={"$q": 1, "$r": 2} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
execute store result score $r vars if data storage mcaml:heap a[]
execute store result score $q vars if data storage mcaml:heap a
