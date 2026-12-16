# entities: 0
# @0: cost=7 ents=0 scores={"$after": 1, "$m": 3, "$r": 5} say=[]
scoreboard players set $r vars 5
data modify storage mcaml:tmp a set value {idx:3}
execute store result score $r vars run function mcaml:m_set with storage mcaml:tmp a
