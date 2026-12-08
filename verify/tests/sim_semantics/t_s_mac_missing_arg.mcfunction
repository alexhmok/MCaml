# entities: 0
# @0: cost=5 ents=0 scores={"$r": 5, "$z": 1} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $r vars 5
data modify storage mcaml:tmp args set value {}
function mcaml:g_mac with storage mcaml:tmp args
scoreboard players add $z vars 1
