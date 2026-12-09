# entities: 0
# @0: cost=6 ents=0 scores={"$r": 0, "$z": 1} say=[]
data modify storage mcaml:heap b set value []
scoreboard players set $r vars 5
execute store success score $r vars run data remove storage mcaml:heap b[-1]
scoreboard players add $z vars 1
