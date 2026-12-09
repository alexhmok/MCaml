# entities: 0
# @0: cost=6 ents=0 scores={"$r": 0} say=[]
data modify storage mcaml:heap b set value 4
execute store result storage mcaml:heap b int 1 run scoreboard players get $unset vars
execute store result score $r vars run data get storage mcaml:heap b 1
