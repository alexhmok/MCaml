# entities: 0
# @0: cost=11 ents=0 scores={"$a": 20, "$b": 6, "$z": 1} say=[]
data modify storage mcaml:heap a set value [10, 20]
scoreboard players set $a vars 5
scoreboard players set $b vars 5
data modify storage mcaml:tmp a set value {idx:-1}
function mcaml:g_add with storage mcaml:tmp a
scoreboard players add $z vars 1
data modify storage mcaml:tmp a set value {idx:1}
function mcaml:g_add with storage mcaml:tmp a
