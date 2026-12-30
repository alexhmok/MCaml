# entities: 0
# @0: cost=43 ents=0 scores={"$a": 1, "$b": 1, "$c": 1, "$d": 6, "$e": 0, "$f": 0, "$g": 0, "$h": 2, "$i": 2} say=["<cd>", "<[\"z\",\"ab\",\"cd\"]>", "<[[1,\"q\",\"q\"],[2,\"q\",\"q\"]]>"]
# sources and targets that select several values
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
execute store result score $a vars run data modify storage mcaml:p u set from storage mcaml:p lst[]
data modify storage mcaml:o v set from storage mcaml:p u
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:p w set value ["z"]
execute store result score $b vars run data modify storage mcaml:p w append from storage mcaml:p lst[]
data modify storage mcaml:o v set from storage mcaml:p w
function mcaml:y_show with storage mcaml:o
execute store result score $c vars run data modify storage mcaml:p w append from storage mcaml:p w[]
execute store result score $d vars run data get storage mcaml:p w
execute store result score $e vars run data modify storage mcaml:p u append from storage mcaml:p lst[]
execute store result score $f vars run data get storage mcaml:p lst[]
execute store result score $g vars run data modify storage mcaml:p w append from storage mcaml:p none[]
execute store result score $h vars run data modify storage mcaml:p lst[] set value "q"
data modify storage mcaml:p ll set value [[1],[2]]
execute store result score $i vars run data modify storage mcaml:p ll[] append from storage mcaml:p lst[]
data modify storage mcaml:o v set from storage mcaml:p ll
function mcaml:y_show with storage mcaml:o
