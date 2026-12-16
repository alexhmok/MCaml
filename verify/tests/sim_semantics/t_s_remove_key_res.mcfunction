# entities: 0
# @0: cost=4 ents=0 scores={"$r": 1} say=[]
data modify storage mcaml:heap b set value {x:1}
execute store result score $r vars run data remove storage mcaml:heap b.x
