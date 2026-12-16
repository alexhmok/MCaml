# entities: 0
# @0: cost=5 ents=0 scores={"$r": 0} say=[]
data modify storage mcaml:heap b set value {}
scoreboard players set $r vars 5
execute store success score $r vars run data modify storage mcaml:heap b append value 3
