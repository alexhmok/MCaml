# entities: 0
# @0: cost=7 ents=0 scores={"$a": 0, "$b": 0, "$c": 0, "$d": 0, "$end": 1} say=[]
# files with a line that does not parse do not load
execute store success score $a vars run function mcaml:y_nohole
execute store success score $b vars run function mcaml:y_nohole with storage mcaml:o
data modify storage mcaml:o a set value "x"
execute store success score $c vars run function mcaml:y_badname with storage mcaml:o
execute store success score $d vars run function mcaml:y_unclosed with storage mcaml:o
function mcaml:y_badval
function mcaml:y_badpath
function mcaml:y_badcomp
scoreboard players set $end vars 1
