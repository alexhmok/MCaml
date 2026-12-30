# entities: 0
# @0: cost=23 ents=0 scores={"$c4": 1, "$c6": 1} say=[] chat=["a", "a"]
# which components parse ($cN set: the macro line did)
data modify storage mcaml:o t set value "{\"text\":\"a\",\"extra\":\"b\"}"
data modify storage mcaml:o k set value "$c0"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"extra\":[1]}"
data modify storage mcaml:o k set value "$c1"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"storage\":\"mcaml:p\",\"nbt\":5}"
data modify storage mcaml:o k set value "$c2"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "true"
data modify storage mcaml:o k set value "$c3"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"score\":{\"name\":\"$n\",\"objective\":\"vars\"}}"
data modify storage mcaml:o k set value "$c4"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":true}"
data modify storage mcaml:o k set value "$c5"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",}"
data modify storage mcaml:o k set value "$c6"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value ""
data modify storage mcaml:o k set value "$c7"
function mcaml:y_comp with storage mcaml:o
