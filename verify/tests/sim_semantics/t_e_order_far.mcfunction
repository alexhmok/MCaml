# entities: 3
# @3: cost=23 ents=3 scores={"$seq": 123, "$ten": 10} say=[]
scoreboard players set $ten vars 10
scoreboard players set $seq vars 0
execute positioned 2 0 0 as @e[tag=t,sort=furthest] run function mcaml:h_seq
