# cost: 4
# `function … with storage` and a `$` macro line cost like their plain forms
data modify storage mcaml:tmp args.v set value 1
function mcaml:h_mac with storage mcaml:tmp args
