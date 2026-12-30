(* cell_share.ml — one copy of a heap cell for several field reads.

   Reading a field of a list / tuple / record / constructor cell goes
   through a macro line, because the cell's index is a run-time value:
   6 commands per field, and vanilla re-parses the line unless the index
   is among the last 8 (about 4 us, measured). A cell read more than once
   is instead copied whole to `mcaml:tmp cell` by one macro line; each
   field is then a plain read of 2 commands (see codegen_helpers.ml,
   [cmd_cell_copy] / [cmd_cell_read]).

   This pass decides, per read, after register allocation, which form it
   takes. Forward dataflow over the CFG: the state is the set of slots
   whose value is the index of the cell now in `mcaml:tmp cell`, plus the
   reads that may have copied it. At a join only slots that hold on every
   path stay. The state is lost where the copy may be overwritten or the
   cells may move: any call, `cmd!`, region exit; and at function entry.
   A slot leaves the set when written, except by a copy from a slot in it.
   A field store loses it too: the slot stored through may name the copied
   cell even if it is not in the set. An allocation changes no cell, and an
   array store none that is read through a copy.

   A pause cannot come between a copy and its reads from another run: one
   task runs at a time ($busy). The old tick guard has no such rule, but
   there the slots holding the index are no safer across a pause.

   MCAML_NO_CELL_SHARE=1 (implied by O0) turns the pass off. *)

open Cfg

type form =
  | Single   (* its own macro getter *)
  | Copy     (* copy the cell, then a plain read *)
  | Shared   (* plain read of the copy made earlier *)

module S = Set.Make (String)
module I = Set.Make (struct type t = int * int let compare = compare end)

type state = { holds : S.t; copies : I.t }

let nothing = { holds = S.empty; copies = I.empty }

let meet a b =
  let holds = S.inter a.holds b.holds in
  if S.is_empty holds then nothing
  else { holds; copies = I.union a.copies b.copies }

let cell_read = function
  | IHead (d, c) | ITail (d, c) | ITagGet (d, c) | IFieldGet (d, c, _) ->
      Some (d, c)
  | _ -> None

let written d st =
  let holds = S.remove d st.holds in
  if S.is_empty holds then nothing else { st with holds }

(* [on_hit site copies]: the read at [site] finds its cell already there. *)
let step ~on_hit site st i =
  match cell_read i with
  | Some (d, c) ->
      if S.mem c st.holds then (on_hit site st.copies; written d st)
      else written d { holds = S.singleton c; copies = I.singleton site }
  | None ->
      match i with
      | ICall _ | IApply _ | ICommand _ | IRegionEnter _ | IRegionExit _
      | IFieldSet _ ->
          nothing
      | ICopy (d, s) when S.mem s st.holds ->
          { st with holds = S.add d st.holds }
      | _ ->
          match instr_def i with
          | Some d -> written d st
          | None -> st

let block_out ~on_hit (b : block) st =
  let st, _ =
    List.fold_left (fun (st, k) i -> (step ~on_hit (b.label, k) st i, k + 1))
      (st, 0) b.instrs
  in
  st

let disabled () = pass_disabled "MCAML_NO_CELL_SHARE"

(* The form of the read at (block label, index in the block). *)
let analyze (cfg : cfg_func) : int * int -> form =
  let reads =
    Array.fold_left (fun n b ->
      List.fold_left (fun n i ->
        if cell_read i = None then n else n + 1) n b.instrs) 0 cfg.blocks in
  if disabled () || reads < 2 then fun _ -> Single
  else begin
    let order = reverse_postorder cfg in
    (* None: not reached yet, i.e. no constraint. *)
    let into : state option array = Array.make (Array.length cfg.blocks) None in
    into.(cfg.entry) <- Some nothing;
    let quiet _ _ = () in
    let changed = ref true in
    while !changed do
      changed := false;
      List.iter (fun l ->
        match into.(l) with
        | None -> ()
        | Some st ->
            let out = block_out ~on_hit:quiet cfg.blocks.(l) st in
            List.iter (fun s ->
              if s <> cfg.entry then begin
                let now =
                  match into.(s) with
                  | None -> out
                  | Some old -> meet old out in
                let same =
                  match into.(s) with
                  | None -> false
                  | Some old ->
                      S.equal old.holds now.holds
                      && I.equal old.copies now.copies in
                if not same then begin
                  into.(s) <- Some now;
                  changed := true
                end
              end) (succs cfg.blocks.(l).term)) order
    done;
    let forms : (int * int, form) Hashtbl.t = Hashtbl.create 16 in
    let on_hit site copies =
      Hashtbl.replace forms site Shared;
      I.iter (fun c -> Hashtbl.replace forms c Copy) copies in
    List.iter (fun l ->
      match into.(l) with
      | Some st -> ignore (block_out ~on_hit cfg.blocks.(l) st)
      | None -> ()) order;
    fun site -> Option.value (Hashtbl.find_opt forms site) ~default:Single
  end
