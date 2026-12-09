# entities: 0
# @0: cost=5 ents=0 scores={"$q": 1, "$r": 1} say=[]
execute store result score $r vars run data modify storage mcaml:heap b set value [1,2,3]
execute store result score $q vars run data modify storage mcaml:heap b set value 7
