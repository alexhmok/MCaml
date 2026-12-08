# entities: 0
# @0: cost=6 ents=0 scores={"$r": 21, "$v": 7} say=[]
scoreboard players set $v vars 7
execute store result storage mcaml:heap b int 3 run scoreboard players get $v vars
execute store result score $r vars run data get storage mcaml:heap b 1
