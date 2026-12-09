# entities: 0
# @0: cost=8 ents=0 scores={"$q": 9, "$r": 5, "$v": 9} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
scoreboard players set $v vars 9
execute store result storage mcaml:heap n.m.k int 1 run scoreboard players get $v vars
execute store result score $q vars run data get storage mcaml:heap n.m.k 1
