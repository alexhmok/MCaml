# entities: 0
# @0: cost=64 ents=0 scores={"$x0": 1, "$x0p": 1, "$x1": -1, "$x2": -1, "$x3": 1, "$x3p": 1, "$x4": 1, "$x4p": 1, "$x5": 1, "$x5p": 1} say=["<->", "<->", "<0.1d>", "<1.0E10d>", "<100.0d>"]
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
data modify storage mcaml:o t set value "emo 1 2"
data modify storage mcaml:o k set value "$x0"
scoreboard players set $x0 vars -1
function mcaml:y_sub with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "s 1 2 3"
data modify storage mcaml:o k set value "$x1"
scoreboard players set $x1 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "s a"
data modify storage mcaml:o k set value "$x2"
scoreboard players set $x2 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "fl"
data modify storage mcaml:o k set value "$x3"
scoreboard players set $x3 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "big"
data modify storage mcaml:o k set value "$x4"
scoreboard players set $x4 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o v set value "-"
data modify storage mcaml:o t set value "whole"
data modify storage mcaml:o k set value "$x5"
scoreboard players set $x5 vars -1
function mcaml:y_sub with storage mcaml:o
function mcaml:y_show with storage mcaml:o
