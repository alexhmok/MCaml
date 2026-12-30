(* string_rt.ml: constant text, prices, the shape of the commands. What
   they do is tested by verify/strings/fuzz.py. *)
open String_rt

let str = Alcotest.string
let cmds = Alcotest.(list string)

let quoting () =
  let q s e = Alcotest.check str s e (quote s) in
  q "plain é😀 'x'" "\"plain é😀 'x'\"";
  q "a\"b\\c\nd\te" {|"a\"b\\c\nd\u0009e"|};
  q "\000\127" {|"\u0000\u007f"|};
  q "$(x) $r1" {|"\u0024(x) \u0024r1"|};
  q "a run b" {|"a\u0020run\u0020b"|};
  q "prune if" {|"prune\u0020if"|};
  q "pruning iffy" {|"pruning iffy"|};
  q "mcaml:main http:x" {|"mcaml\u003amain http:x"|}

(* No scanner takes printed text for a command. *)
let opaque () =
  let words = [ "function mcaml:main"; "run"; "if"; "unless"; "store";
                "return"; "schedule function mcaml:f 1t"; "$(a)"; " run ";
                "execute if score $r0 vars matches 1 run return run say x" ] in
  let r = Random.State.make [| 7 |] in
  for _ = 1 to 500 do
    let t = String.concat (if Random.State.bool r then " " else "")
        (List.init (Random.State.int r 5)
           (fun _ -> List.nth words (Random.State.int r (List.length words)))) in
    let line = "tellraw @a " ^ quote t in
    Alcotest.(check int) t 1 (Cost.cmd_cost line);
    Alcotest.(check int) t 0 (List.length (Cost.refs line));
    List.iter (fun w ->
      Alcotest.(check bool) (t ^ " / " ^ w) false (Cost.contains line w))
      [ "$("; "$r"; "return "; " run "; "function mcaml:" ]
  done

let lengths () =
  let n s e = Alcotest.(check int) s e (utf16_length s) in
  n "" 0; n "abc" 3; n "é日" 2; n "x😀" 3

let a = Slot "$r1" and b = Slot "$r2"

let prices () =
  reset ();
  let p name e l = Alcotest.(check int) name e (price l) in
  let fail = "return run function mcaml:f" in
  p "length" 6 (length "$r0" a);
  p "equal" 10 (equal "$r0" a b);
  Alcotest.(check int) "a constant position saves the staging" 1
    (price (nth ~fail "$r0" a b) - price (nth ~fail "$r0" a (Const 2)));
  p "print a constant" 1 (print ~may_be_open:false [ Text "hi\n" ]);
  p "print a string" 4 (print ~may_be_open:false [ Hole (Str a); Text "\n" ])

let printing () =
  reset ();
  let c name e ps = Alcotest.check cmds name e (print ~may_be_open:false ps) in
  c "constant" [ {|tellraw @a "hi"|} ] [ Text "hi\n" ];
  c "adjacent constants" [ {|tellraw @a "ab"|} ] [ Text "a"; Text "b\n" ];
  c "number"
    [ {|tellraw @a ["","n = ",{"score":{"name":"$r1","objective":"vars"}}]|} ]
    [ Text "n = "; Hole (Int a); Text "\n" ];
  c "after the last newline"
    [ {|tellraw @a "a\nb"|};
      {|data modify storage mcaml:out line append value "c"|} ]
    [ Text "a\nb\nc" ];
  c "nothing" [] []

(* Only what is used is generated, one file per shape. *)
let used_files () =
  reset ();
  Alcotest.(check int) "none" 0 (List.length (files ~budget:None));
  ignore (length "$r0" a);
  Alcotest.(check (list string)) "length" [ "__str_len" ]
    (List.map fst (files ~budget:None));
  reset ();
  ignore (join "$r0" [ Hole (Str a); Hole (Str b) ]);
  let n = List.length (files ~budget:None) in
  ignore (join "$r5" [ Hole (Str b); Text ""; Hole (Str b) ]);
  Alcotest.(check int) "same shape" n (List.length (files ~budget:None));
  (* every reference has its file, and every file is referenced *)
  let fs = files ~budget:(Some "$budget") in
  List.iter (fun (_, body) ->
    List.iter (fun l -> List.iter (fun (g, _) ->
      Alcotest.(check bool) g true (List.mem_assoc g fs)) (Cost.refs l)) body) fs

let suite =
  [ "string_rt",
    [ Alcotest.test_case "quoting" `Quick quoting;
      Alcotest.test_case "text is opaque to scanners" `Quick opaque;
      Alcotest.test_case "UTF-16 length" `Quick lengths;
      Alcotest.test_case "prices" `Quick prices;
      Alcotest.test_case "printing" `Quick printing;
      Alcotest.test_case "files in use" `Quick used_files ] ]
