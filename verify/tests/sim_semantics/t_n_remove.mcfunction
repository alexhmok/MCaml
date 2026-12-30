# entities: 0
# @0: cost=17 ents=0 scores={"$a": 1, "$b": 2, "$c": 2, "$d": 0, "$e": 1, "$f": 0, "$g": 1} say=[]
# `data remove` through quoted keys and filters
data modify storage mcaml:p k set value {a:"xyz","b c":"12","q\"":"1","1":"one","é":"ee","a-b":"dash!!"}
data modify storage mcaml:p l set value [{c:"a",n:1},{c:"b",n:2,x:[1,2]},{c:"a",n:3},{c:"d",n:4,x:[]}]
execute store result score $a vars run data remove storage mcaml:p k."b c"
execute store result score $b vars run data remove storage mcaml:p l[{c:"a"}]
execute store result score $c vars run data get storage mcaml:p l
execute store result score $d vars run data remove storage mcaml:p k{a:"no"}
execute store result score $e vars run data remove storage mcaml:p k{a:"xyz"}
execute store success score $f vars if data storage mcaml:p k
execute store result score $g vars run data remove storage mcaml:p l[{c:"b"}].x[0]
