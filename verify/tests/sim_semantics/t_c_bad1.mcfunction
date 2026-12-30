# entities: 0
# @0: cost=28 ents=0 scores={"$c5": 1, "$c6": 1, "$c8": 1} say=[] chat=["a", "a", "x"]
# which components parse ($cN set: the macro line did)
data modify storage mcaml:o t set value "{\"nbt\":\"a\"}"
data modify storage mcaml:o k set value "$c0"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"storage\":\"mcaml:p\",\"nbt\":\"a..b\"}"
data modify storage mcaml:o k set value "$c1"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"score\":{\"name\":\"x\"}}"
data modify storage mcaml:o k set value "$c2"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"extra\":[\"a\"]}"
data modify storage mcaml:o k set value "$c3"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"extra\":[]}"
data modify storage mcaml:o k set value "$c4"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"text\":\"a\",\"junk\":1}"
data modify storage mcaml:o k set value "$c5"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{text:a}"
data modify storage mcaml:o k set value "$c6"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "\"a\" b"
data modify storage mcaml:o k set value "$c7"
function mcaml:y_comp with storage mcaml:o
data modify storage mcaml:o t set value "{\"type\":\"text\",\"text\":\"x\"}"
data modify storage mcaml:o k set value "$c8"
function mcaml:y_comp with storage mcaml:o
