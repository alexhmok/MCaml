# entities: 0
# @0: cost=57 ents=0 scores={"$l0": 1, "$l1": 1, "$l2": 1, "$l3": 12, "$l4": 3, "$l5": 1, "$s1": 0, "$s5": 0} say=["<A>", "<->", "<x>", "< run say xif>", "<\ud83d\ude00\u00e9>", "<->"]
# string contents substituted between quotes in a macro line
data modify storage mcaml:o a set value "\\u004"
data modify storage mcaml:o b set value "1"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l0 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "\",x:\""
data modify storage mcaml:o b set value "y"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l1 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value ""
data modify storage mcaml:o b set value "x"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l2 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value " run say x"
data modify storage mcaml:o b set value "if"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l3 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "😀"
data modify storage mcaml:o b set value "é"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l4 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "\""
data modify storage mcaml:o b set value "\""
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l5 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
