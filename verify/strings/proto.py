"""Prototype of the string runtime (docs/STRINGS_DESIGN.md), as measured on
the server: FILES maps a function name to its text. `w_<op>` wrappers take
string handles in $a $b and numbers in $i $j and leave the result in $d.
Hand-written files, not compiler output; fuzz.py runs them."""
V='vars'; T='mcaml:tmp'; H='mcaml:objpool'
def op(d,o,s): return f'scoreboard players operation {d} {V} {o} {s} {V}'
def stage(k,s): return f'execute store result storage {T} args.{k} int 1 run scoreboard players get {s} {V}'
fin=[op('$arr_result','=','$objpool_next'),f'scoreboard players add $objpool_next {V} 1']
L=lambda sc,p: f'execute store result score {sc} {V} run data get storage {p}'
F={}
F['str_cat']=[f'$data modify storage {T} j.a set from storage {H} cells[$(a)].s',f'$data modify storage {T} j.b set from storage {H} cells[$(b)].s',
 f'data modify storage {H} cells append value {{s:""}}',f'function mcaml:str_cat_go with storage {T} j',
 L('$sl',T+' j.a'),L('$sm',T+' j.b'),op('$sl','+=','$sm'),L('$sm',H+' cells[-1].s'),
 f'execute unless score $sl {V} = $sm {V} run function mcaml:str_cat_slow']+fin
F['str_cat_go']=[f'$data modify storage {H} cells[-1].s set value "$(a)$(b)"']
F['str_cat_slow']=[f'data modify storage {T} j.p set value ["",""]',f'data modify storage {T} j.p[0] set from storage {T} j.a',f'data modify storage {T} j.p[1] set from storage {T} j.b','function mcaml:str_join_slow']
LV=4;N=16
def esc(s,k):
    for _ in range(k): s=s.replace('\\','\\\\').replace('"','\\"')
    return s
lit=lambda s:'"'+esc(s,1)+'"'
F['str_join_slow']=[f'data modify storage {T} j.t set value []','function mcaml:str_split']+['function mcaml:str_round']*LV+[f'data modify storage {H} cells[-1].s set from storage {T} j.t[0]']
F['str_split']=[f'execute unless data storage {T} j.p[0] run return 0',
 f'execute if data storage {T} j{{p:[""]}} run function mcaml:str_drop',
 f'execute unless data storage {T} j.p[0] run return 0',
 f'data modify storage {T} j.c set string storage {T} j.p[0] 0 1',
 f'data modify storage {T} j.p[0] set string storage {T} j.p[0] 1',
 f'execute if data storage {T} j{{c:"\\""}} run data modify storage {T} j.c set value {lit(esc(chr(34),LV))}',
 f'execute if data storage {T} j{{c:"\\\\"}} run data modify storage {T} j.c set value {lit(esc(chr(92),LV))}',
 f'data modify storage {T} j.t append from storage {T} j.c','return run function mcaml:str_split']
# {p:[""]} matches when ANY element is "": drop all empty ones
F['str_drop']=[f'data remove storage {T} j.e',f'data modify storage {T} j.q set value []',f'function mcaml:str_drop1',f'data modify storage {T} j.p set from storage {T} j.q']
F['str_drop1']=[f'execute unless data storage {T} j.p[0] run return 0',L('$sk',T+' j.p[0]'),f'execute if score $sk {V} matches 1.. run data modify storage {T} j.q append from storage {T} j.p[0]',f'data remove storage {T} j.p[0]','return run function mcaml:str_drop1']
F['str_round']=[f'data modify storage {T} j.u set value []','function mcaml:str_group',f'data modify storage {T} j.t set from storage {T} j.u']
F['str_group']=[f'data modify storage {T} j.g set value {{'+','.join(f'c{i}:""' for i in range(N))+'}']+[f'data modify storage {T} j.g.c{i} set from storage {T} j.t[{i}]' for i in range(N)]+[f'data remove storage {T} j.t[0]']*N+[f'function mcaml:str_group_go with storage {T} j.g',f'execute if data storage {T} j.t[0] run return run function mcaml:str_group']
F['str_group_go']=[f'$data modify storage {T} j.u append value "'+''.join(f'$(c{i})' for i in range(N))+'"']
F['str_eq']=[f'$data modify storage {T} j.a set from storage {H} cells[$(a)].s',f'$execute store success score $arr_result {V} run data modify storage {T} j.a set from storage {H} cells[$(b)].s']
F['str_len']=[f'$execute store result score $arr_result {V} run data get storage {H} cells[$(idx)].s']
F['str_sub']=[f'data modify storage {H} cells append value {{s:""}}',f'$data modify storage {H} cells[-1].s set string storage {H} cells[$(a)].s $(i) $(j)']+fin
F['str_nth']=[f'data modify storage {T} j.c set value ""',f'$data modify storage {T} j.c set string storage {H} cells[$(a)].s $(i) $(j)','return run function mcaml:str_code']
F['str_code']=[f'execute if data storage {T} j{{c:"\\""}} run return run scoreboard players set $arr_result {V} 34',f'execute if data storage {T} j{{c:"\\\\"}} run return run scoreboard players set $arr_result {V} 92',f'function mcaml:str_code_go with storage {T} j',
 f'execute if score $arr_result {V} matches 0 run function mcaml:str_code_new']
F['str_code_go']=[f'$execute store result score $arr_result {V} run data get storage mcaml:rt codes."$(c)"']
F['str_code_new']=[f'execute if data storage {T} j{{c:""}} run return 0',L('$arr_result','mcaml:rt tab'),f'data modify storage mcaml:rt tab append from storage {T} j.c',f'execute store result storage {T} j.n int 1 run scoreboard players get $arr_result {V}',f'function mcaml:str_code_add with storage {T} j']
F['str_code_add']=[f'$data modify storage mcaml:rt codes."$(c)" set value $(n)']
F['str_chr']=[f'data modify storage {H} cells append value {{s:""}}',f'$data modify storage {H} cells[-1].s set from storage mcaml:rt tab[$(idx)]']+fin
F['str_of_int']=[f'data modify storage {H} cells append value {{s:""}}',f'execute store result storage {T} j.i int 1 run scoreboard players get $n {V}',f'data modify storage {H} cells[-1].s set string storage {T} j.i']+fin
F['int_of_str']=[f'$data modify storage {T} j.s set from storage {H} cells[$(idx)].s',f'scoreboard players set $ok {V} 0',f'function mcaml:int_of_str_go with storage {T} j']
F['int_of_str_go']=[f'$execute store success score $ok {V} run scoreboard players set $arr_result {V} $(s)']
F['str_cmp']=[f'$data modify storage {T} j.a set from storage {H} cells[$(a)].s',f'$data modify storage {T} j.b set from storage {H} cells[$(b)].s',
 L('$sl',T+' j.a'),L('$sm',T+' j.b'),op('$hi','=','$sl'),op('$hi','<','$sm'),f'scoreboard players set $lo {V} 0',f'scoreboard players set $two {V} 2',f'execute if score $lo {V} < $hi {V} run function mcaml:str_cmp_step',
 f'execute if score $lo {V} = $sl {V} if score $lo {V} = $sm {V} run return run scoreboard players set $arr_result {V} 0',
 f'execute if score $lo {V} = $sl {V} run return run scoreboard players set $arr_result {V} -1',
 f'execute if score $lo {V} = $sm {V} run return run scoreboard players set $arr_result {V} 1',
 f'execute store result storage {T} j.i int 1 run scoreboard players get $lo {V}',f'scoreboard players add $lo {V} 1',f'execute store result storage {T} j.j int 1 run scoreboard players get $lo {V}',
 f'function mcaml:str_cmp_pick with storage {T} j',f'data modify storage {T} j.c set from storage {T} j.x','function mcaml:str_code',op('$sl','=','$arr_result'),
 f'data modify storage {T} j.c set from storage {T} j.y','function mcaml:str_code',op('$sl','-=','$arr_result'),
 f'execute store success score $arr_result {V} if score $sl {V} matches 1..',f'execute if score $sl {V} matches ..-1 run scoreboard players set $arr_result {V} -1']
F['str_cmp_pick']=[f'$data modify storage {T} j.x set string storage {T} j.a $(i) $(j)',f'$data modify storage {T} j.y set string storage {T} j.b $(i) $(j)']
F['str_cmp_step']=[op('$mid','=','$lo'),op('$mid','+=','$hi'),f'scoreboard players add $mid {V} 1',op('$mid','/=','$two'),
 f'execute store result storage {T} j.i int 1 run scoreboard players get $lo {V}',f'execute store result storage {T} j.j int 1 run scoreboard players get $mid {V}',f'function mcaml:str_cmp_pick with storage {T} j',
 f'execute store success score $ne {V} run data modify storage {T} j.x set from storage {T} j.y',
 f'execute if score $ne {V} matches 0 run scoreboard players operation $lo {V} = $mid {V}',f'execute if score $ne {V} matches 1 run scoreboard players operation $hi {V} = $mid {V}',f'execute if score $ne {V} matches 1 run scoreboard players remove $hi {V} 1',
 f'execute if score $lo {V} < $hi {V} run return run function mcaml:str_cmp_step']
def snbt(c):
    return lit(c)
tab=[""]+[("" if i in(10,13) else chr(i)) for i in range(1,256)]
F['rt_init']=['data modify storage mcaml:rt tab set value ['+','.join(map(snbt,tab))+']','data modify storage mcaml:rt codes set value {'+','.join(f'{snbt(c)}:{i}' for i,c in enumerate(tab) if c)+'}',
 f'data modify storage {T} args set value {{}}',f'data modify storage {T} j set value {{}}',f'data modify storage {H} cells set value []',f'scoreboard players set $objpool_next {V} 0']
FILES={k:'\n'.join(v)+'\n' for k,v in F.items()}
# call wrappers: handles in $a $b, ints in $i $j
W={'cat':[stage('a','$a'),stage('b','$b'),f'function mcaml:str_cat with storage {T} args',op('$d','=','$arr_result')],
'eq':[stage('a','$a'),stage('b','$b'),f'function mcaml:str_eq with storage {T} args',f'execute store success score $d {V} if score $arr_result {V} matches 0'],
'cmp':[stage('a','$a'),stage('b','$b'),f'function mcaml:str_cmp with storage {T} args',op('$d','=','$arr_result')],
'len':[stage('idx','$a'),f'function mcaml:str_len with storage {T} args',op('$d','=','$arr_result')],
'nth':[stage('a','$a'),stage('i','$i'),op('$e','=','$i'),f'scoreboard players add $e {V} 1',stage('j','$e'),f'function mcaml:str_nth with storage {T} args',op('$d','=','$arr_result')],
'sub':[stage('a','$a'),stage('i','$i'),op('$e','=','$i'),op('$e','+=','$j'),stage('j','$e'),f'function mcaml:str_sub with storage {T} args',op('$d','=','$arr_result')],
'ofint':[l.replace('$n vars','$i vars') for l in F['str_of_int'][:3]]+[op('$d','=','$objpool_next'),f'scoreboard players add $objpool_next {V} 1'],
'toint':[stage('idx','$a'),f'function mcaml:int_of_str with storage {T} args',op('$d','=','$arr_result')],
'chr':[stage('idx','$i'),f'function mcaml:str_chr with storage {T} args',op('$d','=','$arr_result')],
'lit_alloc':[f'data modify storage {H} cells append value {{s:"abc"}}',op('$d','=','$objpool_next'),f'scoreboard players add $objpool_next {V} 1'],
'lit_static':[f'scoreboard players set $d {V} 0'],
'eqlit':[stage('idx','$a'),f'function mcaml:obj_cell with storage {T} args',f'execute store success score $d {V} if data storage {T} cell{{s:"abc"}}'],
'print':[stage('idx','$a'),f'function mcaml:str_bar with storage {T} args'],
}
FILES['obj_cell']=f'$data modify storage {T} cell set from storage {H} cells[$(idx)]\n'
FILES['str_bar']='$bossbar set mcaml:b name {"storage":"mcaml:objpool","nbt":"cells[$(idx)].s","interpret":1}\n'
for k,v in W.items(): FILES['w_'+k]='\n'.join(v)+'\n'
