# entities: 0
# @0: cost=3 ents=0 scores={"$z": 1} say=[]
data modify storage mcaml:tmp a set value {idx:1}
function mcaml:no_such_fn with storage mcaml:tmp a
scoreboard players add $z vars 1
