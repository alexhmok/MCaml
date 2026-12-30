# entities: 0
# @0: cost=25 ents=0 scores={"$a": 1, "$b": 0, "$c": 2, "$e": 10} say=["hit", "both", "root"]
# `if data` with filters whose strings look like commands
data modify storage mcaml:p k set value {a:"xyz","b c":"12","q\"":"1","1":"one","é":"ee","a-b":"dash!!"}
data modify storage mcaml:p l set value [{c:"a",n:1},{c:"b",n:2,x:[1,2]},{c:"a",n:3},{c:"d",n:4,x:[]}]
data modify storage mcaml:p r set value {s:"a run b"}
execute if data storage mcaml:p r{s:"a run b"} run say hit
execute unless data storage mcaml:p r{s:"a run b"} run say miss
execute store success score $a vars if data storage mcaml:p r{s:"a run b"}
execute store success score $b vars if data storage mcaml:p r{s:"a if score"}
execute store result score $c vars if data storage mcaml:p l[{c:"a"}]
execute if data storage mcaml:p k."b c" if data storage mcaml:p l[{c:"b"}] run say both
execute if data storage mcaml:p {r:{s:"a run b"}} run say root
execute store success score $d vars run execute if data storage mcaml:p k{a:"x} y"} run say no
execute if data storage mcaml:p k{a:"xyz"} unless data storage mcaml:p k{a:'"'} run data modify storage mcaml:p u set value " run say x"
execute store result score $e vars run data get storage mcaml:p u
