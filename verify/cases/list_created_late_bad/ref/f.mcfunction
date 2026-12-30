data modify storage mcaml:heap a append value 1
data remove storage mcaml:heap a[-1]
execute if data storage mcaml:heap a run say hi
return 0
