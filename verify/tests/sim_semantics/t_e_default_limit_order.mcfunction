# entities: 3
# @3: cost=16 ents=3 scores={"$seq": 12, "$ten": 10} say=[]
scoreboard players set $ten vars 10
scoreboard players set $seq vars 0
execute as @e[tag=t,limit=2] run function mcaml:h_seq
