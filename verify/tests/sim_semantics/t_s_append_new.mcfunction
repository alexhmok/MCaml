# entities: 0
# @0: cost=6 ents=0 scores={"$q": 1, "$r": 1} say=[]
scoreboard players set $r vars 5
execute store result score $r vars run data modify storage mcaml:heap b append value 3
execute store result score $q vars run data get storage mcaml:heap b
