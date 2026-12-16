# entities: 3
# @3: cost=17 ents=3 scores={"$seq": 12, "$ten": 10} say=[]
scoreboard players set $ten vars 10
scoreboard players set $seq vars 0
execute positioned 0 0 0 as @e[tag=t,distance=..1.5] run function mcaml:h_seq
