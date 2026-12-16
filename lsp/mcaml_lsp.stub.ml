(* Built instead of mcaml_lsp.yojson.ml when yojson is not installed
   (see lsp/dune), so `dune build` never fails for want of it. *)
let () =
  prerr_endline
    "mcaml_lsp: built without yojson; `opam install yojson` and rebuild \
     to get the language server";
  exit 2
