# entities: 0
# @0: cost=7 ents=0 scores={"$q": 4, "$r": 0} say=[]
data modify storage mcaml:heap b set value 4
scoreboard players set $r vars 5
execute store success score $r vars run data modify storage mcaml:heap b append value 3
execute store result score $q vars run data get storage mcaml:heap b 1
