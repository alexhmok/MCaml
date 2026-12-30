# entities: 0
# @0: cost=39 ents=0 scores={"$s2": 0} say=["<{}>", "<{b:\"$(a)\"}>", "<{c:\"\u00e9\ud83d\ude00\"}>", "<100000000000000000000>", "<.333333333333333>"]
# compounds, lists and numbers substituted into a macro line
data modify storage mcaml:o t set value "{}"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s0 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{b:\"$(a)\"}"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s1 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "\"a\",\"b\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s2 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{c:\"é😀\"}"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s3 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "1e20"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s4 vars run function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "0.3333333333333333"
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store success score $s5 vars run function mcaml:y_show with storage mcaml:o
