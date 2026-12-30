# entities: 0
# @0: cost=50 ents=0 scores={} say=["<{a:\"x\\ny\\tz\\r\\b\\f\\x01\\x1F\u007f\"}>", "<{\"+a\":1,\"-a\":4,.a:2,B:7,\"True\":5,_a:3,a:8,a+b:6}>", "<{a:0.001d,b:1.0E-4d,c:1.0E7d,d:9999999.5d,e:0.0d,f:100.0d,g:1.25E-7d,h:1.23456789125E8d}>", "<{a:{b:[[],{}]}}>", "<{a:'both \" and \\' '}>", "<{a:\"' then \\\"\"}>", "<[1.0d,2.5d]>"]
# SNBT literals given to `data modify … set value` by a macro: parses? value?
data modify storage mcaml:o t set value "{a:\"x\\ny\\tz\\r\\b\\f\\x01\\x1f\\x7f\"}"
data modify storage mcaml:o v set value "-"
execute store success score $s0 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{\"+a\":1,\".a\":2,\"_a\":3,\"-a\":4,\"True\":5,\"a+b\":6,\"B\":7,\"a\":8}"
data modify storage mcaml:o v set value "-"
execute store success score $s1 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:0.001,b:0.0001,c:1e7,d:9999999.5,e:-0.0,f:100.0,g:1.25e-7,h:123456789.125}"
data modify storage mcaml:o v set value "-"
execute store success score $s2 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:{b:[[],{}]}}"
data modify storage mcaml:o v set value "-"
execute store success score $s3 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:'both \" and \\' '}"
data modify storage mcaml:o v set value "-"
execute store success score $s4 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "{a:\"' then \\\"\"}"
data modify storage mcaml:o v set value "-"
execute store success score $s5 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
data modify storage mcaml:o t set value "[1.0,2.5]"
data modify storage mcaml:o v set value "-"
execute store success score $s6 vars run function mcaml:y_val with storage mcaml:o
function mcaml:y_show with storage mcaml:o
