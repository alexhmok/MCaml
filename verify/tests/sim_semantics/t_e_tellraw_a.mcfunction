# entities: 0
# @0: cost=5 ents=0 scores={"$r": 0, "$x": 1} say=[]
scoreboard players set $r vars 5
execute store success score $r vars run tellraw @a "x"
scoreboard players add $x vars 1
