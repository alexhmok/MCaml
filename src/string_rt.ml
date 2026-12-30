(* string_rt.ml — the string runtime: commands and helper files.

   A string is an NBT string in an ordinary heap cell, {s:"…"} in
   `mcaml:objpool cells`; its value is the cell's index. Literals are cells
   0..K-1, put back by every end-of-run reset, so using one is a constant.
   A char is its code: 0-255 (Latin-1), or a number given at run time to
   any other UTF-16 unit the program meets. Lengths and positions count
   UTF-16 units.

   How a string's contents get into a command: only as a macro argument,
   which vanilla inserts as it is. Three kinds of line do that:
   - between quotes, in a join. A double quote or backslash in it would
     break out or change, so a line that only stores each text under its
     key comes first and is compared with the arguments: it is equal
     exactly when every argument went in unchanged
     (docs/STRINGS_DESIGN.md §4). Otherwise [slow] cuts the texts around
     these two characters and writes those escaped.
   - as a number, in int_of_string: anything else does not parse.
   - as a quoted key, one unit long, in the code lookup.
   A line that does not parse makes the call fail before it starts, so
   results are given a "nothing happened" value before each such call.

   Helper files are shared and named __str_<x>; [files] returns those the
   commands made since [reset] need. *)

type operand = Slot of string | Const of int

type hole =
  | Str of operand          (* a string *)
  | Int of operand          (* written in decimal *)
  | Chr of operand
  | Bool of operand         (* true / false *)

type piece = Text of string | Hole of hole

let v = Codegen_helpers.obj_name
let args = "mcaml:tmp args"
let j = "mcaml:tmp j"
let pool = "mcaml:objpool cells"
let rt = "mcaml:rt"
let ret = "$arr_result"
let sprintf = Printf.sprintf

(* ---- constant text ---- *)

let utf16_length s =
  let n = ref 0 in
  String.iter (fun c ->
    let c = Char.code c in
    if c land 0xc0 <> 0x80 then incr n;
    if c >= 0xf0 then incr n) s;
  !n

(* Words the compiler's own passes look for in finished commands
   (Cost.cmd_cost, Codegen_cfg's outliner, Yield_unwind). *)
let command_words =
  [ "run"; "if"; "unless"; "store"; "return"; "function"; "execute";
    "schedule"; "with" ]

(* A quoted SNBT string, valid in a value, a filter, a text component and
   a macro line alike. `$` is always escaped (no `$(`, no slot names), and
   so are spaces around [command_words] and every `:` after `mcaml`, so
   that printed text is never taken for a command. *)
let quote s =
  let n = String.length s in
  let word_ends i =          (* the word before position i *)
    let k = ref i in
    while !k > 0 && Cost.is_name_char s.[!k - 1] do decr k done;
    String.sub s !k (i - !k) in
  let word_starts i =
    let k = ref i in
    while !k < n && Cost.is_name_char s.[!k] do incr k done;
    String.sub s i (!k - i) in
  let b = Buffer.create (n + 8) in
  Buffer.add_char b '"';
  String.iteri (fun i c ->
    match c with
    | '"' | '\\' -> Buffer.add_char b '\\'; Buffer.add_char b c
    | '\n' -> Buffer.add_string b "\\n"
    | '$' -> Buffer.add_string b "\\u0024"
    | ':' when word_ends i = "mcaml" -> Buffer.add_string b "\\u003a"
    | ' ' when List.mem (word_ends i) command_words
               || List.mem (word_starts (i + 1)) command_words ->
        Buffer.add_string b "\\u0020"
    | c when Char.code c < 32 || c = '\127' ->
        Buffer.add_string b (sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char b c) s;
  Buffer.add_char b '"';
  Buffer.contents b

(* ---- commands ---- *)

let set d n = sprintf "scoreboard players set %s %s %d" d v n
let copy d s = sprintf "scoreboard players operation %s %s = %s %s" d v s v
let op d o s = sprintf "scoreboard players operation %s %s %s %s %s" d v o s v
let add d n = sprintf "scoreboard players add %s %s %d" d v n
let load d = function Slot s -> copy d s | Const n -> set d n
let put path = function
  | Slot s ->
      sprintf "execute store result storage %s int 1 run scoreboard players \
               get %s %s" path s v
  | Const n -> sprintf "data modify storage %s set value %d" path n
let stage k x = put (args ^ "." ^ k) x
let len d path =
  sprintf "execute store result score %s %s run data get storage %s" d v path
let when_ d range cmd =
  sprintf "execute if score %s %s matches %s run %s" d v range cmd
let alloc d = [ copy d "$objpool_next"; add "$objpool_next" 1 ]
let call ?(from = args) f = sprintf "function mcaml:%s with storage %s" f from

(* ---- the files in use ---- *)

let used : (string, unit) Hashtbl.t = Hashtbl.create 16
(* Joins and messages, by contents. *)
let made : (string list, string) Hashtbl.t = Hashtbl.create 16
let made_files : (string * string list) list ref = ref []

let reset () =
  Hashtbl.reset used; Hashtbl.reset made; made_files := []

(* [f ()], forgetting the helpers it asks for. *)
let quietly f =
  let u = Hashtbl.copy used and m = Hashtbl.copy made and fs = !made_files in
  let restore t saved = Hashtbl.reset t; Hashtbl.replace_seq t (Hashtbl.to_seq saved) in
  Fun.protect f ~finally:(fun () ->
    restore used u; restore made m; made_files := fs)

let use f = Hashtbl.replace used f (); f

(* [body name] under a name of its own; the same body gets the same one. *)
let numbered kind body =
  let key = kind :: body "" in
  match Hashtbl.find_opt made key with
  | Some n -> n
  | None ->
      let n = sprintf "__str_%s%d" kind (Hashtbl.length made) in
      Hashtbl.add made key n;
      made_files := (n, body n) :: !made_files;
      n

(* ---- fixed helpers ---- *)

(* Double quotes and backslashes escaped [k] times. *)
let rec escaped k c =
  if k = 0 then c
  else escaped (k - 1)
      (String.concat "" (List.map (fun ch ->
         (if ch = '"' || ch = '\\' then "\\" else "") ^ String.make 1 ch)
         (List.of_seq (String.to_seq c))))

let width = 16                       (* holes of one round of the slow join *)
let levels = 4                       (* at most width^levels parts *)

let max_make = 1_000_000

(* Marked parts, if any (a filter that finds none would add one). *)
let specials ~above k =
  List.map (fun (id, c) ->
    sprintf "execute if score $sm %s matches %d.. if data storage \
             %s.t[{k:%d}] run data modify storage %s.t[{k:%d}].s set \
             value \"%s\"" v above j id j id
      (escaped (k + 1) c)) [ (1, "\""); (2, "\\") ]

(* [spend n]: take a loop iteration's price off the tick budget, since the
   static prices count a helper's loop once. *)
let helpers ~spend : (string * string list) list =
  let f name = "function mcaml:__str_" ^ name in
  let data fmt = Printf.ksprintf (fun s -> "data modify storage " ^ s) fmt in
  let mk m =             (* doubling loop; [m]: how text goes into quotes *)
    let n x = sprintf "mk%d%s" m x in
    let line t a b = match m with
      | 0 -> sprintf "$data modify storage %s.%s set value \"$(%s)$(%s)\"" j t a b
      | 1 -> sprintf "$data modify storage %s.%s set value '$(%s)$(%s)'" j t a b
      (* backslashes only: twice as many, read back as half *)
      | _ -> sprintf "$data modify storage %s.%s set value \
                      \"$(%s)$(%s)$(%s)$(%s)\"" j t a a b b in
    [ (n "", spend 11 @
        [ when_ "$sn" "0" ("return run " ^ f "mk_end");
          copy "$sh" "$sn"; op "$sh" "%=" "$str2";
          when_ "$sh" "1" (f (n "_add") ^ " with storage " ^ j);
          op "$sn" "/=" "$str2";
          when_ "$sn" "1.." (f (n "_dbl") ^ " with storage " ^ j);
          "return run " ^ f (n "") ]);
      (n "_add", [ line "r" "r" "u" ]);
      (n "_dbl", [ line "u" "u" "u" ]) ] in
  List.map (fun (n, b) -> ("__str_" ^ n, b)) (
  [ ("len", [ "$" ^ len ret (pool ^ "[$(a)].s") ]);
    ("keep", [ "$" ^ data "%s keep set from storage %s[$(a)]" rt pool ]);
    (* 1 = different *)
    ("ne",
     [ "$" ^ data "%s.a set from storage %s[$(a)].s" j pool;
       sprintf "$execute store success score %s %s run data modify storage \
                %s.a set from storage %s[$(b)].s" ret v j pool ]);
    (* `0$(i)`: a negative position does not parse. The rest of the string
       from i on, then its first unit: empty exactly when i is outside. *)
    ("nth",
     [ data "%s.c set value \"\"" j;
       "$" ^ data "%s.c set string storage %s[$(a)].s 0$(i)" j pool;
       data "%s.c set string storage %s.c 0 1" j j;
       f "code_go" ^ " with storage " ^ j;
       when_ ret "..0" (f "code_slow") ]);
    ("code",
     [ set ret (-1); f "code_go" ^ " with storage " ^ j;
       when_ ret "..0" (f "code_slow") ]);
    ("code_go",
     [ sprintf "$execute store result score %s %s run data get storage %s \
                codes.\"$(c)\"" ret v rt ]);
    ("code_slow",
     List.map (fun (c, n) ->
       sprintf "execute if data storage %s{c:%s} run return run %s" j c
         (set ret n))
       [ ({|"\""|}, 34); ({|"\\"|}, 92); ({|""|}, -1); ({|"\u0000"|}, 0) ]
     @ [ len ret (rt ^ " tab");
         data "%s tab append value {s:\"\"}" rt;
         data "%s tab[-1].s set from storage %s.c" rt j;
         put (j ^ ".n") (Slot ret);
         f "code_new" ^ " with storage " ^ j ]);
    ("code_new", [ "$" ^ data "%s codes.\"$(c)\" set value $(n)" rt ]);
    (* {s:0}: any string is a change, also the empty one. *)
    ("sub",
     [ data "%s append value {s:0}" pool;
       sprintf "$execute store success score %s %s run data modify storage \
                %s[-1].s set string storage %s[$(a)].s 0$(i) 0$(j)"
         ret v pool pool ]);
    ("chr", [ "$" ^ data "%s append from storage %s tab[$(c)]" pool rt ]);
    ("int",
     [ "$" ^ data "%s.s set from storage %s[$(a)].s" j pool;
       set "$ok" 0; f "int_go" ^ " with storage " ^ j ]);
    ("int_go",
     [ sprintf "$execute store success score $ok %s run scoreboard players \
                set %s %s $(s)" v ret v ]);
    ("make",
     [ "$" ^ data "%s.u set from storage %s tab[$(c)].s" j rt;
       data "%s.r set value \"\"" j;
       sprintf "execute if data storage %s{u:\"\\\"\"} run return run %s" j (f "mk1");
       sprintf "execute if data storage %s{u:\"\\\\\"} run return run %s" j (f "mk2");
       f "mk0" ]);
    ("mk_end",
     [ data "%s append value {s:\"\"}" pool;
       data "%s[-1].s set from storage %s.r" pool j ]);
    (* compare: the common prefix by bisection, then the next units *)
    ("cmp",
     [ "$" ^ data "%s.a set from storage %s[$(a)].s" j pool;
       "$" ^ data "%s.b set from storage %s[$(b)].s" j pool;
       len "$sl" (j ^ ".a"); len "$sm" (j ^ ".b");
       copy "$sh" "$sl"; op "$sh" "<" "$sm"; set "$sn" 0;
       sprintf "execute if score $sn %s < $sh %s run %s" v v (f "cmp_step");
       sprintf "execute if score $sn %s = $sl %s if score $sn %s = $sm %s \
                run return run %s" v v v v (set ret 0);
       sprintf "execute if score $sn %s = $sl %s run return run %s" v v (set ret (-1));
       sprintf "execute if score $sn %s = $sm %s run return run %s" v v (set ret 1);
       put (j ^ ".i") (Slot "$sn"); add "$sn" 1; put (j ^ ".j") (Slot "$sn");
       f "cmp_cut" ^ " with storage " ^ j;
       data "%s.c set from storage %s.x" j j; f "code"; copy "$sl" ret;
       data "%s.c set from storage %s.y" j j; f "code"; op "$sl" "-=" ret;
       set ret 1; when_ "$sl" "..-1" (set ret (-1)) ]);
    ("cmp_cut",
     [ "$" ^ data "%s.x set string storage %s.a $(i) $(j)" j j;
       "$" ^ data "%s.y set string storage %s.b $(i) $(j)" j j ]);
    ("cmp_step", spend 19 @
     [ copy "$mid" "$sn"; op "$mid" "+=" "$sh"; add "$mid" 1;
       op "$mid" "/=" "$str2";
       put (j ^ ".i") (Slot "$sn"); put (j ^ ".j") (Slot "$mid");
       f "cmp_cut" ^ " with storage " ^ j;
       sprintf "execute store success score $sk %s run data modify storage \
                %s.x set from storage %s.y" v j j;
       when_ "$sk" "0" (copy "$sn" "$mid");
       when_ "$sk" "1" (copy "$sh" "$mid");
       when_ "$sk" "1" (sprintf "scoreboard players remove $sh %s 1" v);
       sprintf "execute if score $sn %s < $sh %s run return run %s" v v
         (f "cmp_step") ]);
    (* The slow join. j.p: the texts, {s:…}, last one first; j.t: the
       parts in order, as they go between quotes, k:1 and k:2 marking an
       escaped double quote and backslash; $sm counts them. A text that
       does not survive quoting is halved until one unit is left. *)
    ("slow",
     [ data "%s.t set value []" j; set "$sm" 0; f "split";
       when_ "$sm" (sprintf "%d.." (width + 1)) (f "many");
       f "group";
       data "%s append from storage %s.t[0]" pool j ]);
    ("split", spend 22 @
     [ sprintf "execute unless data storage %s.p[0] run return 0" j;
       data "%s.x set value 0" j;
       f "try" ^ sprintf " with storage %s.p[-1]" j;
       sprintf "execute store success score $sk %s run data modify storage \
                %s.x set from storage %s.p[-1].s" v j j;
       when_ "$sk" "0" (f "whole");
       when_ "$sk" "1" (f "cut");
       "return run " ^ f "split" ]);
    ("try", [ "$" ^ data "%s.x set value \"$(s)\"" j ]);
    ("whole",
     [ data "%s.t append from storage %s.p[-1]" j j;
       sprintf "data remove storage %s.p[-1]" j; add "$sm" 1 ]);
    ("cut",
     [ len "$sl" (j ^ ".p[-1].s");
       when_ "$sl" "2.." ("return run " ^ f "halve");
       data "%s.c set from storage %s.p[-1].s" j j;
       sprintf "execute if data storage %s{c:\"\\\"\"} run data modify \
                storage %s.t append value {k:1,s:\"%s\"}" j j (escaped 2 "\"");
       sprintf "execute if data storage %s{c:\"\\\\\"} run data modify \
                storage %s.t append value {k:2,s:\"%s\"}" j j (escaped 2 "\\");
       sprintf "data remove storage %s.p[-1]" j; add "$sm" 1 ]);
    ("halve",
     [ op "$sl" "/=" "$str2"; put (j ^ ".h") (Slot "$sl");
       data "%s.p append value {s:\"\"}" j;
       f "halve_go" ^ " with storage " ^ j ]);
    ("halve_go",
     [ "$" ^ data "%s.p[-1].s set string storage %s.p[-2].s 0 $(h)" j j;
       "$" ^ data "%s.p[-2].s set string storage %s.p[-2].s $(h)" j j ]);
    (* More parts than one line takes: rounds of [width], each of which
       undoes one escaping, so escape once more per extra round. *)
    ("many",
     List.concat (List.init (levels - 1) (fun i ->
       let k = i + 2 in
       let above = int_of_float (float width ** float (k - 1)) + 1 in
       specials ~above k))
     @ [ f "round" ]);
    ("round", spend 6 @
     [ data "%s.u set value []" j; f "round_go";
       data "%s.t set from storage %s.u" j j;
       len "$sm" (j ^ ".t");
       when_ "$sm" (sprintf "%d.." (width + 1)) ("return run " ^ f "round") ]);
    ("round_go", spend (3 * width + 6) @
     [ f "group";
       data "%s.u append from storage %s.t[0]" j j ]
     @ List.init width (fun _ -> sprintf "data remove storage %s.t[0]" j)
     @ [ sprintf "execute if data storage %s.t[0] run return run %s" j
           (f "round_go") ]);
    (* t[0] := the first [width] parts joined *)
    ("group",
     [ data "%s.g set value {%s}" j
         (String.concat "," (List.init width (sprintf "c%d:\"\""))) ]
     @ List.init width (fun i ->
         data "%s.g.c%d set from storage %s.t[%d].s" j i j i)
     @ [ f "group_go" ^ " with storage " ^ j ^ ".g" ]);
    ("group_go",
     [ "$" ^ data "%s.t[0] set value {s:\"%s\"}" j
         (String.concat "" (List.init width (sprintf "$(c%d)"))) ]);
  ] @ mk 0 @ mk 1 @ mk 2)

let files ~budget =
  let spend n = match budget with
    | None -> []
    | Some b -> [ sprintf "scoreboard players remove %s %s %d" b v n ] in
  let all = helpers ~spend in
  let seen = Hashtbl.create 16 in
  let rec visit n =
    if not (Hashtbl.mem seen n) then begin
      Hashtbl.add seen n ();
      match List.assoc_opt n all with
      | None -> ()
      | Some b -> List.iter (fun l -> List.iter (fun (g, _) -> visit g)
                                (Cost.refs l)) b
    end in
  Hashtbl.iter (fun n () -> visit n) used;
  List.filter (fun (n, _) -> Hashtbl.mem seen n) all @ List.rev !made_files

let price commands =
  let table = Hashtbl.create 64 in
  List.iter (fun (n, b) -> Hashtbl.replace table n b)
    (helpers ~spend:(fun _ -> []) @ !made_files);
  Cost.cost_table table ~stop:(fun _ -> false) commands

(* ---- operations ---- *)

let length d a = [ stage "a" a; call (use "__str_len"); copy d ret ]

let differ a b = [ stage "a" a; stage "b" b; call (use "__str_ne") ]

let equal d a b =
  differ a b
  @ [ sprintf "execute store success score %s %s if score %s %s matches 0"
        d v ret v ]

let not_equal d a b = differ a b @ [ copy d ret ]

(* `mcaml:tmp cell` holds a copy of the string's cell (cell_share.ml). *)
let equal_text d text =
  [ sprintf "execute store success score %s %s if data storage mcaml:tmp \
             cell{s:%s}" d v (quote text) ]

let compare d a b =
  [ stage "a" a; stage "b" b; call (use "__str_cmp"); copy d ret ]

let nth ~fail d a i =
  [ stage "a" a; stage "i" i; set ret (-1); call (use "__str_nth");
    when_ ret "..-1" fail; copy d ret ]

let sub ~fail d a i n =
  let last = match i, n with
    | Const i, Const n when i >= 0 && n >= 0 && i <= max_int - n
                            && i + n < 0x7fffffff -> [ stage "j" (Const (i + n)) ]
    | _ ->
        [ load "$sn" i ]
        @ (match n with
           | Slot s -> [ op "$sn" "+=" s ]
           | Const n when n >= 0 -> [ add "$sn" n ]
           | Const n -> [ load "$sh" (Const n); op "$sn" "+=" "$sh" ])
        @ [ stage "j" (Slot "$sn") ] in
  [ stage "a" a; stage "i" i ] @ last
  @ [ set ret 0; call (use "__str_sub"); when_ ret "0" fail ] @ alloc d

let of_char d c = [ stage "c" c; call (use "__str_chr") ] @ alloc d

let make ~fail d n c =
  [ load "$sn" n;
    sprintf "execute unless score $sn %s matches 0..%d run %s" v max_make fail;
    stage "c" c; call (use "__str_make") ] @ alloc d

let char_of_int ~fail d n =
  [ load ret n;
    sprintf "execute unless score %s %s matches 0..255 run %s" ret v fail;
    copy d ret ]

let of_int d n =
  [ put (j ^ ".i") n;
    sprintf "data modify storage %s append value {s:\"\"}" pool;
    sprintf "data modify storage %s[-1].s set string storage %s.i" pool j ]
  @ alloc d

(* $ok: whether it is one; d: the number if so. *)
let to_int d a =
  [ stage "a" a; call (use "__str_int"); copy d ret ]

(* ---- joins ---- *)

let rec merge = function
  | Text "" :: r -> merge r
  | Text a :: r -> (match merge r with
      | Text b :: r -> Text (a ^ b) :: r
      | r -> Text a :: r)
  | p :: r -> p :: merge r
  | [] -> []

let keys name = "mcaml:tmp j" ^ name

(* Each hole gets a key in its shape's own compound, so nothing is left
   over there from another one. Handles and codes go in as numbers under
   the same keys of `mcaml:tmp args` first. *)
let join d pieces =
  let pieces = merge pieces in
  let _, keyed = List.fold_left (fun (n, acc) p ->
    match p with
    | Text t -> (n, `T t :: acc)
    | Hole h -> (n + 1, `H (sprintf "h%d" n, h) :: acc)) (0, []) pieces in
  let keyed = List.rev keyed in
  let holes = List.filter_map (function `H h -> Some h | `T _ -> None) keyed in
  if holes = [] then
    let t = String.concat "" (List.map (function `T t -> t | `H _ -> "") keyed) in
    sprintf "data modify storage %s append value {s:%s}" pool (quote t) :: alloc d
  else begin
    let unquoted s = let q = quote s in String.sub q 1 (String.length q - 2) in
    let result = String.concat "" (List.map (function
      | `T t -> unquoted t | `H (k, _) -> sprintf "$(%s)" k) keyed) in
    let macro = List.exists (fun (_, h) ->
      match h with Str _ | Chr _ -> true | Int _ | Bool _ -> false) holes in
    let slow = numbered "p" (fun name ->
      let n = List.length keyed in
      sprintf "data modify storage %s.p set value [%s]" j
        (String.concat "," (List.rev_map (function
           | `T t -> sprintf "{s:%s}" (quote t)
           | `H _ -> "{s:\"\"}") keyed))
      :: List.concat (List.mapi (fun i -> function
           | `T _ -> []
           | `H (k, h) ->
               [ sprintf "data modify storage %s.p[%d].s set %s storage %s.%s" j
                   (n - 1 - i)
                   (match h with Int _ -> "string" | _ -> "from") (keys name) k ])
           keyed)
      @ [ "function mcaml:" ^ use "__str_slow" ]) in
    let mine = keys slow in
    let go = numbered "g" (fun _ ->
      [ sprintf "$data modify storage %s.x set value {%s}" j
          (String.concat "," (List.map (fun (k, h) ->
             match h with
             | Int _ -> sprintf "%s:$(%s)" k k
             | _ -> sprintf "%s:\"$(%s)\"" k k) holes));
        sprintf "execute store success score $sk %s run data modify storage \
                 %s.x set from storage %s" v j mine;
        sprintf "$execute if score $sk %s matches 0 run data modify storage \
                 %s append value {s:\"%s\"}" v pool result ]) in
    let start = numbered "j" (fun _ ->
      List.filter_map (fun (k, h) ->
        match h with
        | Str _ -> Some (sprintf "$data modify storage %s.%s set from storage \
                                  %s[$(%s)].s" mine k pool k)
        | Chr _ -> Some (sprintf "$data modify storage %s.%s set from storage \
                                  %s tab[$(%s)].s" mine k rt k)
        | Int _ | Bool _ -> None) holes
      @ [ set "$sk" 1; sprintf "function mcaml:%s with storage %s" go mine;
          when_ "$sk" "1" ("function mcaml:" ^ slow) ]) in
    List.concat_map (fun (k, h) ->
      match h with
      | Str x | Chr x -> [ stage k x ]
      | Int x -> [ put (mine ^ "." ^ k) x ]
      | Bool (Const n) ->
          [ sprintf "data modify storage %s.%s set value %s" mine k
              (if n = 0 then "\"false\"" else "\"true\"") ]
      | Bool (Slot s) ->
          [ sprintf "data modify storage %s.%s set value \"false\"" mine k;
            when_ s "1" (sprintf "data modify storage %s.%s set value \"true\""
                           mine k) ]) holes
    @ [ (if macro then call start else "function mcaml:" ^ start) ] @ alloc d
  end

(* ---- output ---- *)

let line_buffer = "mcaml:out line"
let clear_line = sprintf "data modify storage %s set value []" line_buffer
let shown_line =
  "{\"storage\":\"mcaml:out\",\"nbt\":\"line[]\",\"separator\":\"\",\
   \"interpret\":true}"

let from_storage sid path =
  sprintf "{\"storage\":\"%s\",\"nbt\":\"%s\",\"interpret\":true}" sid path

(* One chat message. [~after_line]: the text held back so far comes first
   and is dropped. *)
let message ~after_line pieces =
  let staged = ref [] and n = ref 0 in
  let staged_part x f =
    match x with
    | Const c -> f (string_of_int c)
    | Slot _ ->
        let k = sprintf "h%d" !n in
        incr n;
        staged := stage k x :: !staged;
        f (sprintf "$(%s)" k) in
  let parts = List.map (function
    | Text t -> quote t
    | Hole (Int (Const n)) -> quote (string_of_int n)
    | Hole (Int (Slot s)) ->
        sprintf "{\"score\":{\"name\":\"%s\",\"objective\":\"%s\"}}" s v
    | Hole (Str x) -> staged_part x (fun i ->
        from_storage "mcaml:objpool" (sprintf "cells[%s].s" i))
    | Hole (Chr x) -> staged_part x (fun i ->
        from_storage rt (sprintf "tab[%s].s" i))
    | Hole (Bool x) -> staged_part x (fun i ->
        from_storage rt (sprintf "bool[%s]" i))) (merge pieces) in
  let parts = if after_line then shown_line :: parts else parts in
  let body = match parts with
    | [] -> "\"\""
    | [ p ] -> p
    | ps -> sprintf "[\"\",%s]" (String.concat "," ps) in
  let line = "tellraw @a " ^ body in
  (if !staged = [] then [ line ]
   else List.rev !staged @ [ call (numbered "m" (fun _ -> [ "$" ^ line ])) ])
  @ if after_line then [ clear_line ] else []

(* Text held back until a newline. *)
let hold pieces =
  List.concat_map (fun p ->
    let app fmt = Printf.ksprintf (sprintf "data modify storage %s append %s"
                                     line_buffer) fmt in
    let indexed x src =
      match x with
      | Const n -> [ app "from storage %s" (src (string_of_int n)) ]
      | Slot _ ->
          [ stage "h0" x;
            call (numbered "h" (fun _ ->
              [ "$" ^ app "from storage %s" (src "$(h0)") ])) ] in
    match p with
    | Text t -> [ app "value %s" (quote t) ]
    | Hole (Int (Const n)) -> [ app "value \"%d\"" n ]
    | Hole (Int x) -> [ put (j ^ ".i") x; app "string storage %s.i" j ]
    | Hole (Str x) -> indexed x (sprintf "%s[%s].s" pool)
    | Hole (Chr x) -> indexed x (sprintf "%s tab[%s].s" rt)
    | Hole (Bool x) -> indexed x (sprintf "%s bool[%s]" rt)) (merge pieces)

let rec split_last_newline before = function
  | [] -> None
  | Text t :: r when String.contains t '\n' ->
      let i = String.rindex t '\n' in
      Some (List.rev (Text (String.sub t 0 i) :: before),
            Text (String.sub t (i + 1) (String.length t - i - 1)) :: r)
  | p :: r -> split_last_newline (p :: before) r

let print ~may_be_open pieces =
  (* the last newline of the constant text: search from the end *)
  let rec go before = function
    | [] -> None
    | p :: r ->
        (match go (p :: before) r with
         | Some _ as x -> x
         | None -> split_last_newline before [ p ]
                   |> Option.map (fun (m, rest) -> (m, rest @ r))) in
  match go [] (merge pieces) with
  | None -> hold pieces
  | Some (m, rest) -> message ~after_line:may_be_open m @ hold rest

(* Whatever is held back, as a message of its own. *)
let flush =
  [ sprintf "execute if data storage %s[0] run tellraw @a %s" line_buffer
      shown_line;
    clear_line ]

(* ---- load, reset, failure ---- *)

let char_text i =
  if i = 34 || i = 92 then sprintf "\"\\%c\"" (Char.chr i)
  else if i >= 33 && i < 127 && i <> 36 then sprintf "\"%c\"" (Char.chr i)
  else sprintf "\"\\u%04x\"" i

let init_file = "__strings_init"

let reset_file = "__str_reset"

let init literals =
  let all f = String.concat "," (List.init 256 f) in
  (* Storage outlives the program: a key that an earlier one left in a
     shape of the same number would send every such join the slow way. *)
  List.filter_map (fun (n, _) ->
    if String.starts_with ~prefix:"__str_p" n
    then Some ("data remove storage " ^ keys n) else None) (List.rev !made_files)
  @ [ sprintf "data modify storage %s tab set value [%s]" rt
      (all (fun i -> sprintf "{s:%s}" (char_text i)));
    sprintf "data modify storage %s codes set value {%s}" rt
      (all (fun i -> sprintf "%s:%d" (char_text i) i));
    sprintf "data modify storage %s bool set value [\"false\",\"true\"]" rt;
    sprintf "data modify storage %s lits set value [%s]" rt
      (String.concat "," (List.map (fun s -> sprintf "{s:%s}" (quote s))
                            literals));
    sprintf "data modify storage %s set value {}" j;
    clear_line;
    set "$str2" 2 ]

let reset_pool n =
  [ sprintf "data modify storage %s set from storage %s lits" pool rt;
    set "$objpool_next" n ]

(* The end of a region that gives a string: [truncate] drops the cells from
   number [mark] on. A string from before the region stays where it is. *)
let leave_region ~truncate d mark =
  let inside cmd = sprintf "execute if score %s %s >= %s %s run %s" d v mark v cmd in
  [ stage "a" (Slot d); inside (call (use "__str_keep")) ]
  @ truncate
  @ [ inside (sprintf "data modify storage %s append from storage %s keep" pool rt);
      inside (sprintf "scoreboard players add $objpool_next %s 1" v);
      inside (copy d mark) ]

type failure = Nth | Sub | Make | Chr_range

(* Runs right after the failed operation: its operands are still staged. *)
let failure_body ~held ~where ~stop kind =
  let arg p = sprintf "{\"storage\":\"mcaml:tmp\",\"nbt\":\"args.%s\"}" p in
  let score s = sprintf "{\"score\":{\"name\":\"%s\",\"objective\":\"%s\"}}" s v in
  let size = call (use "__str_len") in
  let before, what = match kind with
    | Nth ->
        ([ size ],
         [ quote "position "; arg "i"; quote " is outside the string (length ";
           score ret; quote ")" ])
    | Sub ->                             (* drop the cell for the result *)
        ([ sprintf "data remove storage %s[{s:0}]" pool; size ],
         [ quote "String.sub: positions "; arg "i"; quote " to "; arg "j";
           quote " are not in the string (length "; score ret; quote ")" ])
    | Make -> ([], [ quote "String.make: bad length "; score "$sn" ])
    | Chr_range ->
        ([], [ quote "Char.chr: "; score ret; quote " is not in 0..255" ]) in
  before @ (if held then flush else [])
  @ [ sprintf "tellraw @a [{\"text\":\"\",\"color\":\"red\"},%s,%s]"
        (quote (sprintf "[MCaml] %s: " where)) (String.concat "," what) ]
  @ stop
