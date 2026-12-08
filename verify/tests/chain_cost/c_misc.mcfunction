# cost: 5
# schedule, say, data each cost 1
schedule function mcaml:h_one 1000t
say chain
data modify storage mcaml:tmp chain set value 1
data remove storage mcaml:tmp chain
