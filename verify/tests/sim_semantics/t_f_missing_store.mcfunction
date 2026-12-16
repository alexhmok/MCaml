# entities: 0
# @0: cost=4 ents=0 scores={"$r": 0, "$z": 1} say=[]
scoreboard players set $r vars 5
execute store result score $r vars run function mcaml:no_such_fn
scoreboard players add $z vars 1
