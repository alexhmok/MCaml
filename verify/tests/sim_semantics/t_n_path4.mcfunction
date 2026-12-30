# entities: 0
# @0: cost=49 ents=0 scores={"$g0": 1, "$g0p": 1, "$g0r": 3, "$g3": 1, "$g3p": 1, "$g3r": 6, "$g4": 1, "$g4p": 1, "$g4r": 3, "$g5": 1, "$g5p": 1, "$g5r": 6, "$g6": 1, "$g6p": 1, "$g6r": 4, "$g7": 0, "$g7p": 1, "$g7r": 0} say=[]
# NBT paths in `data get`: $gNp the path parsed, $gN it succeeded, $gNr result
data modify storage mcaml:p k set value {a:"xyz","b c":"12","q\"":"1","1":"one","é":"ee","a-b":"dash!!"}
data modify storage mcaml:p l set value [{c:"a",n:1},{c:"b",n:2,x:[1,2]},{c:"a",n:3},{c:"d",n:4,x:[]}]
data modify storage mcaml:o t set value "\"k\".a"
data modify storage mcaml:o k set value "$g0"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "l[{c:\"b\"}"
data modify storage mcaml:o k set value "$g1"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "l[0]n"
data modify storage mcaml:o k set value "$g2"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.a-b"
data modify storage mcaml:o k set value "$g3"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "l[{c:\"d\"}]"
data modify storage mcaml:o k set value "$g4"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k{}"
data modify storage mcaml:o k set value "$g5"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "l"
data modify storage mcaml:o k set value "$g6"
function mcaml:y_get with storage mcaml:o
data modify storage mcaml:o t set value "k.a[0]"
data modify storage mcaml:o k set value "$g7"
function mcaml:y_get with storage mcaml:o
