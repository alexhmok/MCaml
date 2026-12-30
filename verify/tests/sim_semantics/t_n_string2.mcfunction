# entities: 0
# @0: cost=104 ents=0 scores={"$x0": 0, "$x0p": 1, "$x1": 0, "$x1p": 1, "$x2": 0, "$x2p": 1, "$x3": 1, "$x3p": 1, "$x4": 1, "$x4p": 1, "$x5": 0, "$x5p": 1, "$x6": 1, "$x6p": 1, "$x7": 1, "$x7p": 1, "$x8": 1, "$x8p": 1} say=["<->", "<->", "<->", "<>", "<>", "<->", "<cd>", "<cd>", "<\ud83d\ude00>"]
# `set string storage SRC [start] [end]`
data modify storage mcaml:p s set value "hello"
data modify storage mcaml:p i set value 1234
data modify storage mcaml:p neg set value -7
data modify storage mcaml:p dbl set value 1.5
data modify storage mcaml:p li set value [1]
data modify storage mcaml:p co set value {a:1}
data modify storage mcaml:p em set value ""
data modify storage mcaml:p lst set value ["ab","cd"]
data modify storage mcaml:p emo set value "x😀y"
data modify storage mcaml:p b set value 5b
data modify storage mcaml:p fl set value 0.1
data modify storage mcaml:p big set value 1e10
data modify storage mcaml:p whole set value 100.0
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "li"
data modify storage mcaml:o k set value "$x0"
scoreboard players set $x0 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "co"
data modify storage mcaml:o k set value "$x1"
scoreboard players set $x1 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "none"
data modify storage mcaml:o k set value "$x2"
scoreboard players set $x2 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "em"
data modify storage mcaml:o k set value "$x3"
scoreboard players set $x3 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "em 0 0"
data modify storage mcaml:o k set value "$x4"
scoreboard players set $x4 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "em 0 1"
data modify storage mcaml:o k set value "$x5"
scoreboard players set $x5 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "lst[1]"
data modify storage mcaml:o k set value "$x6"
scoreboard players set $x6 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "lst[]"
data modify storage mcaml:o k set value "$x7"
scoreboard players set $x7 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "emo 1 3"
data modify storage mcaml:o k set value "$x8"
scoreboard players set $x8 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
