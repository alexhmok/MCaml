# entities: 0
# @0: cost=49 ents=0 scores={"$g0": 1, "$g0p": 1, "$g0r": 3, "$g1": 1, "$g1p": 1, "$g1r": 3, "$g2": 1, "$g2p": 1, "$g2r": 3, "$g3": 1, "$g3p": 1, "$g3r": 2, "$g4": 1, "$g4p": 1, "$g4r": 1, "$g5": 1, "$g5p": 1, "$g5r": 1} say=[]
# NBT paths in `data get`: $gNp the path parsed, $gN it succeeded, $gNr result
data modify storage mcaml:p k set value {a:"xyz","b c":"12","q\"":"1","1":"one","é":"ee","a-b":"dash!!"}
data modify storage mcaml:p l set value [{c:"a",n:1},{c:"b",n:2,x:[1,2]},{c:"a",n:3},{c:"d",n:4,x:[]}]
data modify storage mcaml:o t set value "k.a"
data modify storage mcaml:o k set value "$g0"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.\"a\""
data modify storage mcaml:o k set value "$g1"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.'a'"
data modify storage mcaml:o k set value "$g2"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.\"b c\""
data modify storage mcaml:o k set value "$g3"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.\"q\\\"\""
data modify storage mcaml:o k set value "$g4"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.'q\"'"
data modify storage mcaml:o k set value "$g5"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.\"\""
data modify storage mcaml:o k set value "$g6"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.\"b c"
data modify storage mcaml:o k set value "$g7"
function mcaml:y_get with storage mcaml:o
