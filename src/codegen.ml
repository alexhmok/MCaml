(* codegen.ml — top-level compile driver.

   After M3c-1a, compile is split into two stages so the M3c inliner can
   operate on a table of already-lowered CFGs between them:

     - compile_def_to_cfg   : AST def    -> cfg_func option
         (knormal -> tco -> cfg_build; no optimize/regalloc yet)
     - compile_cfg_to_files : cfg_func   -> (fname, cmds) list
         (optimize -> regalloc -> codegen_cfg)

   The driver in main.ml calls the two halves separately so it can run
   Inline.run on the full function table after Phase 1. *)

open Ast

let compile_def_to_cfg (d : def) : Cfg.cfg_func option =
  match d with
  | Val _ | Do _ | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ -> None
  | Fun (name, params, _, body) ->
      (* Positions for the errors only the CFG passes can raise. A region
         is told apart by its result type, which is what is rejected; an
         array_make only if it is the one candidate. *)
      let regions = Ast.find_locs (function Region _ -> true | _ -> false) body in
      List.iter (fun (e, l) ->
        Srcloc.note_site ("region in " ^ name) l;
        match e with
        | Region (tr, _) ->
            Srcloc.note_site
              (Printf.sprintf "region in %s: %s" name
                 (Typing_unify.string_of_typ !tr)) l
        | _ -> ()) regions;
      Srcloc.note_site ("array_make in " ^ name)
        (match Ast.find_locs (function
           | App ("array_make", [n; _]) ->
               (match strip_loc n with Int _ -> false | _ -> true)
           | _ -> false) body with
         | [(_, l)] -> l
         | _ -> Srcloc.loc_of_name name);
      let norm = Knormal.normalize_fun params body in
      let optimized = Tco.optimize_tail name norm in
      Some (Cfg_build.of_kexpr name params optimized)

(* [reaches_back fn_table self callee]: can a call to [callee] reach
   [self] again through direct ICall / TTail edges of [fn_table]? Used
   only by codegen_cfg's arm-outlining cost heuristic (a recursive call
   marks its arm hot), so an over-approximation just declines an
   outlining; closure applications (IApply) are not followed. *)
let reaches_back (fn_table : (string, Cfg.cfg_func) Hashtbl.t)
    (self : string) (callee : string) : bool =
  let seen = Hashtbl.create 16 in
  let rec go f =
    f = self
    || (not (Hashtbl.mem seen f) && begin
          Hashtbl.add seen f ();
          match Hashtbl.find_opt fn_table f with
          | None -> false
          | Some cfg ->
              Array.exists (fun (b : Cfg.block) ->
                List.exists (function
                  | Cfg.ICall (_, g, _) -> go g
                  | _ -> false) b.instrs
                || (match b.term with Cfg.TTail (g, _) -> go g | _ -> false))
                cfg.Cfg.blocks
        end)
  in
  go callee

(* Phase 3 front half: optimize -> loop check -> mutual tail -> regalloc.
   Split from [emit_cfg] so the 3b call-window pass can see every
   function's final slot count before any function is emitted. *)
let prepare_cfg ?fn_table ?epilogue ?(optimized = false)
    (cfg : Cfg.cfg_func) : unit =
  (* [optimized]: the P2 driver path already ran Optimize.run_core /
     Inline.run_post / Optimize.finish on the whole table. *)
  if not optimized then Optimize.run ?fn_table cfg;
  (* F6a/F6b: loop_detect is only meaningful post-optimize (LICM/unroll/
     SROA have already run), and this is before regalloc — exactly the
     point §13.12's F6 decision names, reusing the existing
     Optimize->Regalloc->Codegen sequence rather than adding a new
     whole-table pass. *)
  Closure_spec.check_hot_loop cfg;
  (* 3a: tail calls to other functions -> TTail. After every pass that
     reads TTail as a self loop, before regalloc/liveness so the dropped
     call no longer pins any slot. Needs the whole table to vet callees. *)
  Option.iter (fun fn_table -> Mutual_tail.run ~fn_table ?epilogue cfg) fn_table;
  Regalloc_cfg.alloc cfg

(* Phase 3 back half: codegen of an allocated cfg. *)
let emit_cfg ?fn_table ?closure_layout ?clobbers (cfg : Cfg.cfg_func)
    : (string * string list) list =
  Codegen_cfg.emit ?closure_layout ?clobbers
    ?recursive_call:(if Sys.getenv_opt "MCAML_OUTLINE_HOT" = Some "0" then None
                     else Option.map (fun t -> reaches_back t cfg.Cfg.fname) fn_table)
    cfg

let compile_cfg_to_files
    ?fn_table ?closure_layout ?epilogue ?optimized (cfg : Cfg.cfg_func)
  : (string * string list) list =
  prepare_cfg ?fn_table ?epilogue ?optimized cfg;
  emit_cfg ?fn_table ?closure_layout cfg
