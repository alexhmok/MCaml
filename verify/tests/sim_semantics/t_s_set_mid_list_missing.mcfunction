# entities: 0
# @0: cost=4 ents=0 scores={"$r": 0} say=[]
data modify storage mcaml:heap b set value {}
execute store success score $r vars run data modify storage mcaml:heap b.l[0] set value 1
