# entities: 0
# @0: cost=69 ents=0 scores={"$s4": 0} say=["<-56>", "<5>", "<5>", "<5>", "<->", "<3000000000>", "<-1>", "<1.5>", "<1.5>", "<1.5>"]
# SNBT literals given to `data modify … set value` by a macro: parses? value?
data modify storage mcaml:o t set value "200ub"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "5s"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "5L"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "5i"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "3000000000"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "3000000000L"
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "4294967295ui"
data modify storage mcaml:o v set value "-"
execute store success score $s6 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "1.5"
data modify storage mcaml:o v set value "-"
execute store success score $s7 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "1.5f"
data modify storage mcaml:o v set value "-"
execute store success score $s8 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "1.5d"
data modify storage mcaml:o v set value "-"
execute store success score $s9 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
