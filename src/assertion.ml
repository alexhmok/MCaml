(* assertion.ml — what a failed `assert` does.

   desugar.ml turns `assert e` into `if e then () else` a jump to a file
   `__assert<N>`, one per assertion in the source. It prints the position
   in chat and stops the whole run, using the scheduler's unwinding
   (yield_unwind.ml): a function that returns 1 makes every caller return
   as well. A pause does the same but leaves records that say where to go
   on; here `__abort`, one tick later, throws away whatever records,
   saved frames and heap cells the run left behind. `$busy` stays 1 until
   then, so nothing starts in between, and `$ret` is unset, so a failed
   run cannot be taken for one that returned something.

   MCAML_YIELD_UNWIND=0 has no unwinding: the message is printed and only
   the function holding the assertion returns. *)

let absurd = "__absurd"

let prefix = "__assert"

let is_file n =
  let p = String.length prefix in
  String.length n > p
  && String.sub n 0 p = prefix
  && String.for_all (fun c -> c >= '0' && c <= '9')
       (String.sub n p (String.length n - p))

(* Reverse order; the N of the first is the length of its tail. *)
let sites : Srcloc.t list ref = ref []

let reset () = sites := []

let fail_command loc =
  let n = List.length !sites in
  sites := loc :: !sites;
  Printf.sprintf "return run function mcaml:%s%d" prefix n

let json_escape s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | '"' | '\\' -> Buffer.add_char b '\\'; Buffer.add_char b c
    | c when Char.code c < 32 -> Buffer.add_char b ' '
    | c -> Buffer.add_char b c) s;
  Buffer.contents b

let files ~heap =
  let unwinds = Yield_unwind.enabled () in
  let site n (l : Srcloc.t) =
    (Printf.sprintf "%s%d" prefix n,
     [ Printf.sprintf
         "tellraw @a {\"text\":\"[MCaml] Assertion failed: %s:%d\",\
          \"color\":\"red\"}" (json_escape (Filename.basename l.Srcloc.file)) l.Srcloc.line;
       if unwinds then "return run function mcaml:" ^ Yield_unwind.fail_file
       else "return 0" ]) in
  List.mapi site (List.rev !sites)
  @ if unwinds then Yield_unwind.abort_files ~heap else []
