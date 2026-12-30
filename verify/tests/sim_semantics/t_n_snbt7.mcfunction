# entities: 0
# @0: cost=69 ents=0 scores={"$s9": 0} say=["<[\"a\",\"b\"]>", "<{}>", "<{a:1}>", "<{a:1}>", "<{a:2}>", "<{a:2,b:1}>", "<{\"x y\":1}>", "<{'q\"':1}>", "<{\"1\":2}>", "<->"]
# SNBT literals given to `data modify … set value` by a macro: parses? value?
data modify storage mcaml:o t set value "[\"a\",\"b\"]"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{}"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:1}"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:1,}"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:1,a:2}"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{b:1,a:2}"
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{\"x y\":1}"
data modify storage mcaml:o v set value "-"
execute store success score $s6 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{'q\"':1}"
data modify storage mcaml:o v set value "-"
execute store success score $s7 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{1:2}"
data modify storage mcaml:o v set value "-"
execute store success score $s8 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a 1}"
data modify storage mcaml:o v set value "-"
execute store success score $s9 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
