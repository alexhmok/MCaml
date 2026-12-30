# entities: 0
# @0: cost=96 ents=0 scores={"$n": 77, "$n0": 5, "$n1": -5, "$n10": 77, "$n11": 2147483647, "$n12": 77, "$n13": -2147483648, "$n14": 77, "$n15": 77, "$n16": 77, "$n17": 77, "$n18": 77, "$n19": 77, "$n2": 77, "$n3": 7, "$n4": 0, "$n5": 77, "$n6": 77, "$n7": 77, "$n8": 77, "$n9": 77, "$nl": 77, "$s10": 0, "$s12": 0, "$s14": 0, "$s15": 0, "$s16": 0, "$s17": 0, "$s18": 0, "$s19": 0, "$s2": 0, "$s5": 0, "$s6": 0, "$s7": 0, "$s8": 0, "$s9": 0} say=[]
# string contents as a `scoreboard players set` amount
data modify storage mcaml:o t set value "5"
scoreboard players set $n vars 77
execute store success score $s0 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n0 vars = $n vars
data modify storage mcaml:o t set value "-5"
scoreboard players set $n vars 77
execute store success score $s1 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n1 vars = $n vars
data modify storage mcaml:o t set value "+5"
scoreboard players set $n vars 77
execute store success score $s2 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n2 vars = $n vars
data modify storage mcaml:o t set value "007"
scoreboard players set $n vars 77
execute store success score $s3 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n3 vars = $n vars
data modify storage mcaml:o t set value "-0"
scoreboard players set $n vars 77
execute store success score $s4 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n4 vars = $n vars
data modify storage mcaml:o t set value "5 "
scoreboard players set $n vars 77
execute store success score $s5 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n5 vars = $n vars
data modify storage mcaml:o t set value " 5"
scoreboard players set $n vars 77
execute store success score $s6 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n6 vars = $n vars
data modify storage mcaml:o t set value ""
scoreboard players set $n vars 77
execute store success score $s7 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n7 vars = $n vars
data modify storage mcaml:o t set value "0x10"
scoreboard players set $n vars 77
execute store success score $s8 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n8 vars = $n vars
data modify storage mcaml:o t set value "1_0"
scoreboard players set $n vars 77
execute store success score $s9 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n9 vars = $n vars
data modify storage mcaml:o t set value "5.0"
scoreboard players set $n vars 77
execute store success score $s10 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n10 vars = $n vars
data modify storage mcaml:o t set value "2147483647"
scoreboard players set $n vars 77
execute store success score $s11 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n11 vars = $n vars
data modify storage mcaml:o t set value "2147483648"
scoreboard players set $n vars 77
execute store success score $s12 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n12 vars = $n vars
data modify storage mcaml:o t set value "-2147483648"
scoreboard players set $n vars 77
execute store success score $s13 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n13 vars = $n vars
data modify storage mcaml:o t set value "abc"
scoreboard players set $n vars 77
execute store success score $s14 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n14 vars = $n vars
data modify storage mcaml:o t set value "5 6"
scoreboard players set $n vars 77
execute store success score $s15 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n15 vars = $n vars
data modify storage mcaml:o t set value "--5"
scoreboard players set $n vars 77
execute store success score $s16 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n16 vars = $n vars
data modify storage mcaml:o t set value "-"
scoreboard players set $n vars 77
execute store success score $s17 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n17 vars = $n vars
data modify storage mcaml:o t set value "٣"
scoreboard players set $n vars 77
execute store success score $s18 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n18 vars = $n vars
data modify storage mcaml:o t set value "5;"
scoreboard players set $n vars 77
execute store success score $s19 vars run function mcaml:y_int with storage mcaml:o
scoreboard players operation $n19 vars = $n vars
data modify storage mcaml:o t set value "5\n"
scoreboard players set $n vars 77
function mcaml:y_int with storage mcaml:o
scoreboard players operation $nl vars = $n vars
