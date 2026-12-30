# entities: 0
# @0: cost=50 ents=0 scores={} say=["<1.5>", "<-2.25>", "<123456789>", "<.00001>", "<-7>", "<$(b)>", "<[]>"]
# compounds, lists and numbers substituted into a macro line
data modify storage mcaml:o t set value "1.5"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s0 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "-2.25"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s1 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "123456789.0"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s2 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "0.00001"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s3 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "-7"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s4 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"$(b)\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s5 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[]"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s6 vars run function mcaml:y_show with storage mcaml:o
