# entities: 0
# @0: cost=25 ents=0 scores={"$c6": 1, "$c8": 1} say=[] chat=["a", "a"]
# which components parse ($cN set: the macro line did)
data modify storage mcaml:o t set value "5"
data modify storage mcaml:o k set value "$c0"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{}"
data modify storage mcaml:o k set value "$c1"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":5}"
data modify storage mcaml:o k set value "$c2"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "[]"
data modify storage mcaml:o k set value "$c3"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "[\"a\",1]"
data modify storage mcaml:o k set value "$c4"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"color\":\"nocolor\"}"
data modify storage mcaml:o k set value "$c5"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"color\":\"#12ab3F\"}"
data modify storage mcaml:o k set value "$c6"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"bold\":\"yes\"}"
data modify storage mcaml:o k set value "$c7"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"bold\":1}"
data modify storage mcaml:o k set value "$c8"
function mcaml:y_comp with storage mcaml:o
