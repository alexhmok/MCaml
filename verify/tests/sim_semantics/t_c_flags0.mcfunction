# entities: 0
# @0: cost=23 ents=0 scores={"$n": -42} say=[] chat=["q\"z", "'q\"z'", "'q\"z'", "'q\"z'", "q\"z", "'q\"z'", "'q\"z'", "\"ab\"\"c'd\"\"{}\""]
# text of `tellraw` components (chat = as shown by a boss bar name)
data modify storage mcaml:p s set value "q\"z"
data modify storage mcaml:p i set value 42
data modify storage mcaml:p l set value ["ab","c'd","{}"]
data modify storage mcaml:p m set value [{v:"x"},{v:7},{v:"y"}]
data modify storage mcaml:p e set value ""
data modify storage mcaml:p js set value '{"text":"PWN"}'
data modify storage mcaml:p co set value {text:"T",extra:["U"]}
data modify storage mcaml:p sc set value {score:{name:"$n",objective:"vars"}}
data modify storage mcaml:p li set value ["A",{text:"B"}]
data modify storage mcaml:p nl set value "a\nb"
data modify storage mcaml:p cc set value {b:1,a:["x","y\"z"],"k k":{}}
data modify storage mcaml:p em set value []
scoreboard players set $n vars -42
data modify storage mcaml:p both set value "a'b\"c\\"
tellraw @a {"storage":"mcaml:p","nbt":"s","interpret":true}
tellraw @a {"storage":"mcaml:p","nbt":"s","interpret":false}
tellraw @a {"storage":"mcaml:p","nbt":"s","interpret":0}
tellraw @a {"storage":"mcaml:p","nbt":"s","interpret":"true"}
tellraw @a {"storage":"mcaml:p","nbt":"s","interpret":2.5}
tellraw @a {"storage":"mcaml:p","nbt":"s","interpret":{}}
tellraw @a {"storage":"mcaml:p","nbt":"s","plain":true}
tellraw @a {"storage":"mcaml:p","nbt":"l[]","separator":""}
