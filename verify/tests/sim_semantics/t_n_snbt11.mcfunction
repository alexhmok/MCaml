# entities: 0
# @0: cost=59 ents=0 scores={"$s1": 0, "$s4": 0, "$s5": 0, "$s6": 0, "$s7": 0, "$s9": 0} say=["<0>", "<->", "<0>", "<.5>", "<->", "<->", "<->", "<->", "<1>", "<->"]
# SNBT literals given to `data modify … set value` by a macro: parses? value?
data modify storage mcaml:o t set value "0b"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "00"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "0."
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "00.5"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:1 b:2}"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[1,,2]"
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "foo(1)"
data modify storage mcaml:o v set value "-"
execute store success score $s6 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "bool(\"a\")"
data modify storage mcaml:o v set value "-"
execute store success score $s7 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "TRUE"
data modify storage mcaml:o v set value "-"
execute store success score $s8 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:b c}"
data modify storage mcaml:o v set value "-"
execute store success score $s9 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
