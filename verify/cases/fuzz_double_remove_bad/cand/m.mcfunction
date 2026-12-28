execute if score $r2 vars < $ref_a vars if score $r1 vars = param_1 vars run data modify storage mcaml:objpool cells set value [{h:10,t:2147483647},{h:1,t:1}]
data modify storage mcaml:objpool cells append value {h:-2147483648}
$execute store result score $r1 vars run data get storage mcaml:heap a[$(i)] 1
