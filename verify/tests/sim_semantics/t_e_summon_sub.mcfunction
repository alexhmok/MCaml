# entities: 0,2
# @0: cost=5 ents=1 scores={"$q": 1} say=[]
# @2: cost=5 ents=3 scores={"$q": 1} say=[]
execute summon minecraft:marker run tag @s add q
execute store result score $q vars if entity @e[tag=q]
