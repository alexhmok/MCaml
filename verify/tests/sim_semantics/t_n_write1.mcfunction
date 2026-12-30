# entities: 0
# @0: cost=25 ents=0 scores={"$n": 5, "$v0": 0, "$v1": 6, "$v2": 1, "$v3": 7, "$v4": 1, "$w0": 0, "$w1": 1, "$w2": 1, "$w3": 0, "$w4": 1} say=[]
# writes through quoted keys and filters
data modify storage mcaml:p k set value {a:"xyz","b c":"12","q\"":"1","1":"one","é":"ee","a-b":"dash!!"}
data modify storage mcaml:p l set value [{c:"a",n:1},{c:"b",n:2,x:[1,2]},{c:"a",n:3},{c:"d",n:4,x:[]}]
execute store result score $w0 vars run data modify storage mcaml:p k{a:"no"}.z set value 5
execute store result score $v0 vars run data get storage mcaml:p k.z
execute store result score $w1 vars run data modify storage mcaml:p k{a:"xyz"}.z set value 6
execute store result score $v1 vars run data get storage mcaml:p k.z
execute store result score $w2 vars run data modify storage mcaml:p l[{c:"b"}] set value {c:"b2"}
execute store result score $v2 vars run data get storage mcaml:p l[1]
execute store result score $w3 vars run data modify storage mcaml:p k{a:"no"} set value {}
execute store result score $v3 vars run data get storage mcaml:p k
execute store result score $w4 vars run data modify storage mcaml:p l[{c:"q"}].y append value 3
execute store result score $v4 vars run data get storage mcaml:p l[-1].y
execute store result score $n vars run data get storage mcaml:p l
