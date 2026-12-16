# entities: 0
# @0: cost=7 ents=0 scores={"$q": 3, "$r": 0} say=[]
data modify storage mcaml:heap c set value {x:1,y:2,z:3}
scoreboard players set $r vars 5
execute store result score $r vars run data get storage mcaml:heap c 1
execute store result score $q vars run data get storage mcaml:heap c
