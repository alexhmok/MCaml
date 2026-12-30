# entities: 0
# @0: cost=65 ents=0 scores={"$s5": 0, "$s6": 0, "$s8": 0} say=["<0>", "<-1.25>", "<[]>", "<[1,2]>", "<[1,2]>", "<->", "<->", "<[1,\"a\"]>", "<->", "<[1,2]>"]
# SNBT literals given to `data modify … set value` by a macro: parses? value?
data modify storage mcaml:o t set value "bool(0)"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "-1.25"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[]"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[1,2]"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[1,2,]"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[,]"
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[1 2]"
data modify storage mcaml:o v set value "-"
execute store success score $s6 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[1,\"a\"]"
data modify storage mcaml:o v set value "-"
execute store success score $s7 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[I;1,\"a\"]"
data modify storage mcaml:o v set value "-"
execute store success score $s8 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[ 1 , 2 ]"
data modify storage mcaml:o v set value "-"
execute store success score $s9 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
