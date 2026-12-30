# entities: 0
# @0: cost=13 ents=0 scores={"$a": 0} say=["$(b)|B|$(b)", "r|s|r", "1|2|1"]
# macro calls: one pass of substitution, whole storage, quoted path
data modify storage mcaml:o a set value "$(b)"
data modify storage mcaml:o b set value "B"
function mcaml:y_two with storage mcaml:o
data modify storage mcaml:p a set value "r"
data modify storage mcaml:p b set value "s"
function mcaml:y_two with storage mcaml:p
data modify storage mcaml:p "x y" set value {a:"1",b:"2"}
function mcaml:y_two with storage mcaml:p "x y"
function mcaml:y_two with storage mcaml:p a
execute store success score $a vars run function mcaml:y_two with storage mcaml:p a
