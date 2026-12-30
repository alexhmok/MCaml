# entities: 0
# @0: cost=49 ents=0 scores={"$l0": 3, "$l1": 4, "$l2": 2, "$l3": 1, "$l4": 2, "$l5": 1, "$l6": 3, "$l7": 2} say=[]
# length by `data get`: UTF-16 units
data modify storage mcaml:o t set value "\"a\\nb\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l0 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"\\t\\r\\b\\f\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l1 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"\\ud83d\\ude00\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l2 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"\\ud83d\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l3 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"😀\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l4 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"é\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l5 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"a\\\\n\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l6 vars run data get storage mcaml:o v
data modify storage mcaml:o t set value "\"\\U0001F600\""
data remove storage mcaml:o v
function mcaml:y_val with storage mcaml:o
execute store result score $l7 vars run data get storage mcaml:o v
