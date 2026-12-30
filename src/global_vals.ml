(* global_vals.ml — top-level `val` collection, shared by main.ml and the
   language server (lsp/analysis.ml), which must reject the same programs.
   Moved from main.ml. *)
open Ast

(* Phase G: collect top-level `val` definitions as globals. v1 scope:
   each val's RHS must be an `Array [...]` literal of constants (no
   runtime computation). The val's stable aid is
   `__g_<name>`; typing and knormal are seeded with the binding
   before Phase 1 runs so every function body that references the
   name resolves through the global env. The concatenated init
   commands are emitted as a synthetic `__globals_init.mcfunction`
   that real Minecraft runs at datapack load (wired by
   tools/pack_datapack.py), and that sim test harnesses must run
   explicitly before the function under test. *)
let rec bare = function Loc (_, e) | Annot (e, _) -> bare e | e -> e

let collect program : (string * typ * int list) list =
  let globals : (string * typ * int list) list =
    List.filter_map (fun d ->
      match (match d with
             | Val (n, e) -> Val (n, bare e)
             | d -> d) with
      | Val (name, Array elems) ->
          (* One float makes it a float array: only the type says so, the
             elements are 32-bit ints in storage either way. *)
          let elems = List.map bare elems in
          let has p = List.exists p elems in
          let elt_ty =
            if has (function Float _ -> true | _ -> false) then TFloat
            else match elems with
              | Str _ :: _ -> TString
              | Char _ :: _ -> TChar
              | _ -> TInt in
          let same e =
            match e with
            | Str _ -> elt_ty = TString
            | Char _ -> elt_ty = TChar
            | _ -> elt_ty = TInt || elt_ty = TFloat in
          let ints = List.map (fun e ->
            if not (same e) then
              Srcloc.at_name name (fun () -> failwith (Printf.sprintf
                "global val '%s': the elements have different types" name));
            match e with
            | Int i -> i
            | Char c -> c
            | Str s -> Str_op.literal s
            | Float f ->
                (* Apply the same Q16.16 encoding knormal uses for
                   float literals so a `let lut = [| 1.5; 2.5 |]`
                   produces the expected encoded ints in storage. *)
                let scaled = Float.round (f *. 65536.0) in
                if scaled < -2147483648.0 || scaled > 2147483647.0 then
                  Srcloc.at_name name (fun () -> failwith
                    (Printf.sprintf
                       "global val '%s': float literal %g is out of \
                        range: floats are Q16.16 fixed point and must \
                        lie in [-32768, 32768)" name f));
                int_of_float scaled
            | _ ->
                Ast.at_expr e @@ fun () ->
                failwith
                  (Printf.sprintf
                     "global val '%s': every element must be an int, \
                      float, char or string literal — computed elements \
                      are not supported in a top-level val" name)
          ) elems in
          let ty = TArrStatic (elt_ty, List.length ints) in
          let rec annotated e =
            match e with
            | Loc (_, e) -> annotated e
            | Annot (e, t) ->
                Srcloc.at_name name (fun () ->
                  Typing_unify.unify_msg ty t (Printf.sprintf
                    "'%s' does not have the type it is given" name));
                annotated e
            | _ -> () in
          (match d with Val (_, e) -> annotated e | _ -> ());
          Some (name, ty, ints)
      | Val (name, _) ->
          Srcloc.at_name name @@ fun () ->
          failwith
            (Printf.sprintf
               "global val '%s': a top-level val must be an array \
                literal `[| ... |]` of int, float, char or string \
                literals — for any other value, use a function" name)
      | Do _ | Fun _ | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ -> None
    ) program
  in
  List.iter (fun (name, ty, ints) ->
    let aid = "__g_" ^ name in
    let length = List.length ints in
    Typing.register_global_val name ty;
    Knormal.register_global_array name aid length
  ) globals;
  globals

(* The literals come after the top-level arrays that Storage put on the
   heap, so the numbers in [globals] move with them. *)
let after_permanent globals =
  let n = List.length !Storage.globals_on_heap in
  Str_op.start_at n;
  List.map (fun (g, t, ints) ->
    match t with
    | TArrStatic (TString, _) -> (g, t, List.map (( + ) n) ints)
    | _ -> (g, t, ints)) globals
