(* <out>/manifest.json: entry points, scheduled functions and tick
   counters of a compiled program. See manifest.ml for the format. *)

(* [entries]: (source name, (source param name, zonked type) list,
   zonked return type, is public entry), in source order. [files]: the
   final (post-layout) output files. *)
val write :
  out_dir:string ->
  entries:(string * (string * Ast.typ) list * Ast.typ * bool) list ->
  files:(string * string list) list -> unit
