# entities: 0,1,3
# @0: cost=4 ents=0 scores={"$u": 0} say=[]
# @1: cost=5 ents=2 scores={"$u": 1} say=[]
# @3: cost=7 ents=6 scores={"$u": 3} say=[]
execute as @e[tag=t] run summon minecraft:marker 0 0 0 {Tags:["u"]}
execute store result score $u vars if entity @e[tag=u]
