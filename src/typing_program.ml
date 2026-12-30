(* typing_program.ml — types all the functions of a program (after
   for_lift and build_sigs).

   First attempt: in source order. A call of a function defined later
   sees that function's own type, not a scheme, so a function used at two
   types has to be defined before those uses, and two functions that call
   each other are never polymorphic.

   When that finds an error, everything it did is undone and a second
   attempt types each function after the ones it uses, functions that use
   each other as one group, generalized together. Local functions and
   let-bound lambdas are generalized too (Typing_infer). This is OCaml's
   rule, applied to the whole program as one `let rec .. and ..` that is
   split into its strongly connected parts.

   The first attempt stays because the order is not only a matter of
   generality: `x = y` or `x < y` on operands of unknown type means int,
   so a function that only compares its parameters takes floats when a
   call with floats is typed first. Both attempts are sound on their own;
   a program is accepted if either succeeds. If both fail, the errors of
   the one with fewer are reported (the first, if equal). *)
open Ast
open Typing_core
open Typing_unify
open Typing_infer

type fn = {
  name : string;
  ps : (string * typ) list;
  result : typ;
  code : expr;
}

type error = { at_def : string; exn : exn; loc : Srcloc.t option }

(* Strongly connected parts of the graph, each after the parts it leads
   to; [nodes] gives the order otherwise. *)
let components (nodes : string list) (next : string -> string list)
    : string list list =
  let index = Hashtbl.create 64 and low = Hashtbl.create 64 in
  let stack = ref [] and out = ref [] in
  let rec visit v =
    let i = Hashtbl.length index in
    Hashtbl.replace index v i;
    Hashtbl.replace low v i;
    stack := v :: !stack;
    List.iter (fun w ->
      if not (Hashtbl.mem index w) then visit w;
      if List.mem w !stack then
        Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find low w)))
      (next v);
    if Hashtbl.find low v = i then begin
      let rec pop acc =
        match !stack with
        | w :: rest ->
            stack := rest;
            if w = v then w :: acc else pop (w :: acc)
        | [] -> acc in
      out := pop [] :: !out
    end in
  List.iter (fun v -> if not (Hashtbl.mem index v) then visit v) nodes;
  List.rev !out

let rec root (f : string) : string =
  match Hashtbl.find_opt lambda_parent f with Some p -> root p | None -> f

let run ~(each : (def -> unit) -> def list -> unit)
    ~(refs : string -> (string * typ) list)
    ~(is_loop : string -> bool) (program : program) : unit =
  let all =
    List.filter_map (function
      | Fun (name, ps, result, code) -> Some { name; ps; result; code }
      | _ -> None) program in
  let fns = List.filter (fun f -> not (is_loop f.name)) all in
  let errors = ref [] in
  let guard name f =
    match f () with
    | () -> true
    | exception exn ->
        errors := { at_def = name; exn; loc = Srcloc.loc_of_exn exn } :: !errors;
        false in
  let type_fn f =
    guard f.name (fun () ->
      type_fun_def ~extra_env:(refs f.name) f.name f.ps f.result f.code) in

  (* The helpers lifted out of a definition follow it. Their bodies can
     still constrain its type, so it is generalized after the last. *)
  let source_order () =
    let finish = function
      | Some f -> generalize_fun f.name (List.map snd f.ps) f.result
      | None -> () in
    finish (List.fold_left (fun waiting f ->
      if f.name <> root f.name then (ignore (type_fn f); waiting)
      else begin
        finish waiting;
        if type_fn f then Some f else None
      end) None fns) in

  let uses_first () =
    let family = Hashtbl.create 64 in   (* root -> its functions, in order *)
    List.iter (fun f ->
      let r = root f.name in
      Hashtbl.replace family r
        (Option.value (Hashtbl.find_opt family r) ~default:[] @ [f])) all;
    let members r = Option.value (Hashtbl.find_opt family r) ~default:[] in
    let rec uses acc e =
      let acc =
        match e with
        | (App (f, _) | Closure (f, _)) when Hashtbl.mem family (root f) ->
            root f :: acc
        | _ -> acc in
      List.fold_left uses acc (sub_exprs e) in
    let next r =
      List.sort_uniq compare
        (List.concat_map (fun f -> uses [] f.code) (members r)) in
    let type_rest f =
      if not (Hashtbl.mem typed f.name || is_loop f.name) then begin
        Hashtbl.remove pending_local f.name;
        ignore (type_fn f);
        Hashtbl.replace typed f.name ()
      end in
    (* The lambdas met so far, oldest first, then those in their bodies. *)
    let rec type_lambdas () =
      match List.rev !deferred with
      | [] -> ()
      | waiting ->
          deferred := [];
          List.iter (fun (l, scopes) ->
            List.iter (fun f ->
              if f.name = l then
                within ~scopes ~groups:[] (fun () -> type_rest f))
              (members (root l))) waiting;
          type_lambdas () in
    List.iter (fun part ->
      let ok =
        List.filter (fun f -> f.name = root f.name && type_fn f)
          (List.concat_map members part) in
      type_lambdas ();
      List.iter (fun r ->
        List.iter (fun f ->
          if f.name <> r then (type_rest f; type_lambdas ())) (members r)) part;
      List.iter (fun r -> Hashtbl.replace typed r ()) part;
      let outside = free_outside [] in
      List.iter (fun f ->
        let ps = List.map snd f.ps in
        Hashtbl.replace fun_schemes f.name
          (quantify ~outside (f.result :: ps), ps, f.result)) ok)
      (components (List.filter_map (fun f ->
         if f.name = root f.name then Some f.name else None) all) next) in

  let mark = !trail and pending = Hashtbl.copy pending_local in
  trailing := true;
  source_order ();
  let first = !errors in
  let reported =
    if first = [] then []
    else begin
      undo_to mark;
      Hashtbl.reset fun_schemes;
      Hashtbl.reset pending_local;
      Hashtbl.iter (Hashtbl.replace pending_local) pending;
      Hashtbl.reset typed;
      Hashtbl.reset bind_types;
      deferred := [];
      errors := [];
      general := true;
      uses_first ();
      general := false;
      if List.length !errors < List.length first then !errors else first
    end in
  trailing := false;
  trail := mark;
  each (function
    | Fun (name, _, _, _) ->
        List.iter (fun e ->
          if e.at_def = name then
            match e.loc with
            | Some l -> Srcloc.with_loc l (fun () -> raise e.exn)
            | None -> raise e.exn) reported
    | _ -> ()) program
