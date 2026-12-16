# entities: 0
# @0: cost=7 ents=0 scores={"$r": 20} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data modify storage mcaml:tmp args set value {idx:-1}
function mcaml:g_mac with storage mcaml:tmp args
