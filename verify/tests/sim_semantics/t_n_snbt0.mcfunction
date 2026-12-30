# entities: 0
# @0: cost=67 ents=0 scores={"$s8": 0, "$s9": 0} say=["<a\"b>", "<a\"b>", "<a'b>", "<it's>", "<a\\b>", "<ABC>", "<1>", "<[ ]>", "<->", "<->"]
# SNBT literals given to `data modify … set value` by a macro: parses? value?
data modify storage mcaml:o t set value "\"a\\\"b\""
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "'a\"b'"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "'a\\'b'"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"it's\""
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"a\\\\b\""
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"\\x41\\u0042\\U00000043\""
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"\\N{DIGIT ONE}\""
data modify storage mcaml:o v set value "-"
execute store success score $s6 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"[\\s]\""
data modify storage mcaml:o v set value "-"
execute store success score $s7 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"\\q\""
data modify storage mcaml:o v set value "-"
execute store success score $s8 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"\\x4\""
data modify storage mcaml:o v set value "-"
execute store success score $s9 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
