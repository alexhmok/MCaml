# entities: 0
# @0: cost=5 ents=0 scores={"$r": 5, "$z": 1} say=[]
scoreboard players set $r vars 5
execute store result score $r vars run function mcaml:k_rr_missing
scoreboard players add $z vars 1
