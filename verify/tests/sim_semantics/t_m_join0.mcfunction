# entities: 0
# @0: cost=55 ents=0 scores={"$l0": 6, "$l1": 1, "$l2": 5, "$l3": 1, "$l4": 2, "$l5": 8, "$s1": 0, "$s3": 0} say=["<abcdef>", "<->", "<it'sc>", "<->", "<$(b)$(a)>"]
# string contents substituted between quotes in a macro line
data modify storage mcaml:o a set value "abc"
data modify storage mcaml:o b set value "def"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l0 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "a\"b"
data modify storage mcaml:o b set value "c"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l1 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "it's"
data modify storage mcaml:o b set value "c"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l2 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "a\\"
data modify storage mcaml:o b set value "c"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l3 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o a set value "a\\"
data modify storage mcaml:o b set value "n"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l4 vars run data get storage mcaml:o v
data modify storage mcaml:o a set value "$(b)"
data modify storage mcaml:o b set value "$(a)"
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_join with storage mcaml:o
execute store result score $l5 vars run data get storage mcaml:o v
function mcaml:y_show with storage mcaml:o
