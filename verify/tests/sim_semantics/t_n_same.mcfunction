# entities: 0
# @0: cost=37 ents=0 scores={"$a": 0, "$b": 1, "$c": 0, "$d": 1, "$e": 0, "$f": 1, "$g": 0, "$h": 1, "$i": 0, "$j": 5, "$k": 1} say=[]
# a `set` that changes nothing fails: strings
data modify storage mcaml:p s set value "hello"
data modify storage mcaml:p i set value 1234
data modify storage mcaml:p neg set value -7
data modify storage mcaml:p dbl set value 1.5
data modify storage mcaml:p li set value [1]
data modify storage mcaml:p co set value {a:1}
data modify storage mcaml:p em set value ""
data modify storage mcaml:p lst set value ["ab","cd"]
data modify storage mcaml:p emo set value "x😀y"
data modify storage mcaml:p b set value 5b
data modify storage mcaml:p fl set value 0.1
data modify storage mcaml:p big set value 1e10
data modify storage mcaml:p whole set value 100.0
execute store success score $a vars run data modify storage mcaml:p s set value "hello"
execute store success score $b vars run data modify storage mcaml:p s set value "hellO"
execute store success score $c vars run data modify storage mcaml:p s set from storage mcaml:p s
data modify storage mcaml:p t set value "5"
execute store success score $d vars run data modify storage mcaml:p t set value 5
execute store success score $e vars run data modify storage mcaml:p t set value 5
execute store success score $f vars run data modify storage mcaml:p t set value 5.0
execute store success score $g vars run data modify storage mcaml:p em set value ""
execute store success score $h vars run data modify storage mcaml:p nope set value ""
execute store success score $i vars run data get storage mcaml:p s 1
execute store result score $j vars run data get storage mcaml:p s
execute store result score $k vars run data get storage mcaml:p co
