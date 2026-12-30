# entities: 0
# @0: cost=50 ents=0 scores={} say=["<{a:\"x y\",b:1}>", "<[\"a\",'b\"c',\"it's\"]>", "<{c:\"\\\\\"}>", "<{\"k k\":[1,{z:\"q\"}]}>", "<1>", "<.1>", "<10000000000>"]
# compounds, lists and numbers substituted into a macro line
data modify storage mcaml:o t set value "{a:\"x y\",b:1}"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s0 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[\"a\",\"b\\\"c\",\"it's\"]"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s1 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{c:\"\\\\\"}"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s2 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{\"k k\":[1,{z:\"q\"}]}"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s3 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "1.0"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s4 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "0.1"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s5 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "1e10"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s6 vars run function mcaml:y_show with storage mcaml:o
