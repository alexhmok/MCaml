# entities: 3
# @3: cost=22 ents=3 scores={"$seq": 123, "$ten": 10} say=[]
scoreboard players set $ten vars 10
scoreboard players set $seq vars 0
execute as @e[tag=t] run function mcaml:h_seq
