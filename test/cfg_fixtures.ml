(* Hand-built CFG fixtures. The analysis passes index [cfg.blocks.(label)]
   directly and propagate through [preds], so fixtures must uphold two
   invariants: block labels equal array indices (dense 0..n-1, entry = 0),
   and [preds] is populated from [Cfg.succs]. [mk_func] asserts the first
   and derives the second so individual tests can't get them wrong. *)

open Cfg

let mk_block ?(guards = []) label instrs term =
  { label; instrs; term; preds = []; guards }

let mk_func ?(fname = "f") ?(params = []) ?(slot_count = 0) blocks =
  let blocks = Array.of_list blocks in
  Array.iteri (fun i b -> assert (b.label = i)) blocks;
  Cfg.populate_preds blocks;
  { fname; params; entry = 0; blocks; slot_count;
    preheader_instrs = []; is_template = false }

(* Deep-enough copy for before/after comparisons: passes mutate block
   records ([instrs]/[term]/[guards]/[preds]) and [cfg.blocks] in place;
   instruction values themselves are immutable. *)
let copy_func (f : cfg_func) : cfg_func =
  { f with blocks = Array.map (fun b -> { b with label = b.label }) f.blocks;
           preheader_instrs = f.preheader_instrs }

let table_of (fs : cfg_func list) : (string, cfg_func) Hashtbl.t =
  let t = Hashtbl.create 8 in
  List.iter (fun f -> Hashtbl.replace t f.fname f) fs;
  t

(* Every instruction of every block, in block-array order. *)
let all_instrs (f : cfg_func) : instr list =
  List.concat_map (fun b -> b.instrs) (Array.to_list f.blocks)

(* Every vreg mentioned (def or use) anywhere in [f]: instrs, terms,
   guards. *)
let all_vregs (f : cfg_func) : vreg list =
  let acc = ref [] in
  let add v = if not (List.mem v !acc) then acc := v :: !acc in
  Array.iter (fun b ->
    List.iter (fun i ->
      Option.iter add (instr_def i);
      List.iter add (instr_uses i)) b.instrs;
    List.iter add (term_uses b.term);
    List.iter (fun (v, _) -> add v) b.guards) f.blocks;
  List.rev !acc

(* Check the [preds] invariant: each block's preds equal what
   [Cfg.populate_preds] would compute from the terminators (as sets). *)
let preds_consistent (f : cfg_func) : bool =
  let fresh = Array.map (fun b -> { b with label = b.label }) f.blocks in
  Cfg.populate_preds fresh;
  let norm l = List.sort_uniq compare l in
  Array.for_all2 (fun a b -> norm a.preds = norm b.preds) f.blocks fresh
