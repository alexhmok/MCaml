# entities: 3
# @3: cost=11 ents=3 scores={"$seq": 3, "$ten": 10} say=[]
scoreboard players set $ten vars 10
scoreboard players set $seq vars 0
execute positioned 2 0 0 as @e[tag=t,sort=nearest,limit=1] run function mcaml:h_seq
