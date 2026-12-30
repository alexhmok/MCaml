# entities: 0
# @0: cost=25 ents=0 scores={"$n": 5, "$v0": 1, "$v1": 2, "$v2": 9, "$v3": 7, "$v4": 5, "$w0": 1, "$w1": 1, "$w2": 2, "$w3": 1, "$w4": 1} say=[]
# writes through quoted keys and filters
data modify storage mcaml:p k set value {a:"xyz","b c":"12","q\"":"1","1":"one","é":"ee","a-b":"dash!!"}
data modify storage mcaml:p l set value [{c:"a",n:1},{c:"b",n:2,x:[1,2]},{c:"a",n:3},{c:"d",n:4,x:[]}]
execute store result score $w0 vars run data modify storage mcaml:p w."x y" set value 1
execute store result score $v0 vars run data get storage mcaml:p w."x y"
execute store result score $w1 vars run data modify storage mcaml:p w."a" set value 2
execute store result score $v1 vars run data get storage mcaml:p w.a
execute store result score $w2 vars run data modify storage mcaml:p l[{c:"a"}].n set value 9
execute store result score $v2 vars run data get storage mcaml:p l[-2].n
execute store result score $w3 vars run data modify storage mcaml:p l[{c:"z"}].n set value 7
execute store result score $v3 vars run data get storage mcaml:p l[-1].n
execute store result score $w4 vars run data modify storage mcaml:p m{a:1}.b set value 5
execute store result score $v4 vars run data get storage mcaml:p m.b
execute store result score $n vars run data get storage mcaml:p l
