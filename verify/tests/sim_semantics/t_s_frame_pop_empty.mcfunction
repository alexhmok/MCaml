# entities: 0
# @0: cost=9 ents=0 scores={"$n": 0, "$q": 1, "$r": 0} say=[]
data modify storage mcaml:stk frames set value []
execute store result score $r vars run data get storage mcaml:stk frames[-1].f0 1
execute store success score $q vars store result storage mcaml:stk frames[-1].f0 int 1 run scoreboard players get $c256 vars
execute store result score $n vars run data get storage mcaml:stk frames
