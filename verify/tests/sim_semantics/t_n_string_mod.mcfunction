# entities: 0
# @0: cost=39 ents=0 scores={"$a": 1, "$b": 4, "$c": 0, "$d": 1, "$e": 1, "$f": 1, "$g": 1, "$h": 0, "$i": 1} say=["<1234>", "<[\"ab\",\"cd\",\"1234\",\"el\"]>"]
# `set string` onto its own source, `append string`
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
execute store result score $a vars run data modify storage mcaml:p s set string storage mcaml:p s 1
execute store result score $b vars run data get storage mcaml:p s
execute store result score $c vars run data modify storage mcaml:p s set string storage mcaml:p s
execute store result score $d vars run data modify storage mcaml:p lst append string storage mcaml:p i
data modify storage mcaml:o v set from storage mcaml:p lst[2]
function mcaml:y_show with storage mcaml:o
execute store result score $e vars run data modify storage mcaml:p lst append string storage mcaml:p s 0 2
data modify storage mcaml:o v set from storage mcaml:p lst
function mcaml:y_show with storage mcaml:o
execute store result score $f vars run data modify storage mcaml:p new.x set string storage mcaml:p s
execute store success score $g vars if data storage mcaml:p new{x:"ello"}
execute store result score $h vars run data modify storage mcaml:p s append string storage mcaml:p i
data modify storage mcaml:p q set value {}
execute store result score $i vars run data modify storage mcaml:p q."a b" set string storage mcaml:p s 0 1
