(* How each heap-cell field read is emitted: see cell_share.ml. *)
type form =
  | Single   (* its own macro getter *)
  | Copy     (* copy the cell to `mcaml:tmp cell`, then a plain read *)
  | Shared   (* plain read of the copy made earlier *)

(* By (block label, index of the instruction in the block). *)
val analyze : Cfg.cfg_func -> int * int -> form
