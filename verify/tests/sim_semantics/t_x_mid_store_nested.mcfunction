# entities: 0
# @0: cost=8 ents=0 scores={"$b": -3, "$q": -3, "$u": -3} say=[]
scoreboard players set $b vars -3
execute unless data storage mcaml:heap nope[0] store result score $u vars run execute store result storage mcaml:heap m.idx int 1 run scoreboard players get $b vars
execute store result score $q vars run data get storage mcaml:heap m.idx 1
