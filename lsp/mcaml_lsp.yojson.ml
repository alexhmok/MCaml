(* mcaml_lsp.ml — MCaml language server (PRODUCTION_PLAN 6d).

   Speaks LSP over stdin/stdout (JSON-RPC 2.0 with Content-Length
   framing, hand-rolled on yojson). Full-text sync: every didOpen /
   didChange re-runs the compiler front end on the whole document
   (Analysis.analyze) and publishes its diagnostics. Hover shows the
   type of the identifier under the cursor; definition jumps to its
   binder (a local let/param/pattern/for binder or a top-level fun/val,
   also in an included file).

   Positions: Analysis works in bytes. The server offers the client
   "utf-8" position encoding (LSP 3.17 positionEncoding) and, when the
   client does not support it, converts every incoming and outgoing
   character offset between UTF-16 code units and bytes.

   Never writes .mcfunction files and never runs codegen, so it cannot
   affect compiler output. Logs go to stderr. A malformed message is
   answered with a JSON-RPC error and the server keeps running. *)

module J = Yojson.Safe
module U = Yojson.Safe.Util

(* ---- UTF-8 ------------------------------------------------------------- *)

(* Valid UTF-8 copy of [s]: each invalid byte becomes U+FFFD. Applied to
   every string the server sends (a lexer error quotes the raw byte it
   choked on, which may be half of a multibyte character). *)
let sanitize (s : string) : string =
  if String.is_valid_utf_8 s then s
  else begin
    let b = Buffer.create (String.length s) in
    let n = String.length s in
    let rec go i =
      if i < n then begin
        let d = String.get_utf_8_uchar s i in
        if Uchar.utf_decode_is_valid d then
          Buffer.add_string b (String.sub s i (Uchar.utf_decode_length d))
        else Buffer.add_utf_8_uchar b Uchar.rep;
        go (i + max 1 (Uchar.utf_decode_length d))
      end
    in
    go 0;
    Buffer.contents b
  end

let rec sanitize_json (j : J.t) : J.t =
  match j with
  | `String s -> `String (sanitize s)
  | `Assoc kvs -> `Assoc (List.map (fun (k, v) -> (sanitize k, sanitize_json v)) kvs)
  | `List l -> `List (List.map sanitize_json l)
  | j -> j

(* Byte offset in [line] -> UTF-16 code units, and back. Offsets past
   the end of the line extrapolate one unit per byte. *)
let utf16_of_byte (line : string) (byte : int) : int =
  let n = String.length line in
  let rec go i units =
    if i >= byte || i >= n then units + max 0 (byte - max i n)
    else
      let d = String.get_utf_8_uchar line i in
      let len = max 1 (Uchar.utf_decode_length d) in
      let u = Uchar.to_int (Uchar.utf_decode_uchar d) in
      go (i + len) (units + if u >= 0x10000 then 2 else 1)
  in
  go 0 0

let byte_of_utf16 (line : string) (units : int) : int =
  let n = String.length line in
  let rec go i u =
    if u >= units then i
    else if i >= n then i + (units - u)
    else
      let d = String.get_utf_8_uchar line i in
      let len = max 1 (Uchar.utf_decode_length d) in
      let w = if Uchar.to_int (Uchar.utf_decode_uchar d) >= 0x10000 then 2 else 1 in
      go (i + len) (u + w)
  in
  go 0 0

let utf8_positions = ref false   (* negotiated at initialize *)

(* ---- framing ----------------------------------------------------------- *)

type incoming =
  | Msg of string           (* a framed body *)
  | Bad_header of string    (* header block without a usable length *)
  | Eof

let max_body = 64 * 1024 * 1024

(* Header lines up to the blank line. A header field may be preceded by
   garbage on its line (left over after a frame we could not read), so
   look for "content-length:" anywhere in the line: that resynchronizes
   on the next well-formed frame. *)
let read_message () : incoming =
  let find_sub hay needle =
    let lh = String.length hay and ln = String.length needle in
    let rec go i =
      if i + ln > lh then None
      else if String.sub hay i ln = needle then Some i
      else go (i + 1)
    in
    go 0
  in
  let rec headers len seen =
    match In_channel.input_line stdin with
    | None -> Eof
    | Some l ->
        let l = String.trim l in
        if l = "" then
          if not seen then headers len seen  (* stray blank line *)
          else
            match len with
            | Ok n -> body n
            | Error why -> Bad_header why
        else
          let low = String.lowercase_ascii l in
          match find_sub low "content-length:" with
          | Some i ->
              let v = String.trim (String.sub l (i + 15) (String.length l - i - 15)) in
              let len =
                match int_of_string_opt v with
                | Some n when n >= 0 && n <= max_body
                              && String.for_all (fun c -> c >= '0' && c <= '9') v ->
                    Ok n
                | _ -> Error ("invalid Content-Length: " ^ v)
              in
              headers len true
          | None -> headers len true
  and body n =
    match really_input_string stdin n with
    | s -> Msg s
    | exception End_of_file -> Eof
  in
  headers (Error "missing Content-Length") false

let send (j : J.t) =
  let s = J.to_string (sanitize_json j) in
  Printf.printf "Content-Length: %d\r\n\r\n%s%!" (String.length s) s

let respond id result =
  send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_error id code msg =
  send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id);
                 ("error", `Assoc [ ("code", `Int code);
                                    ("message", `String msg) ]) ])

let notify meth params =
  send (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String meth);
                 ("params", params) ])

(* ---- URIs ---------------------------------------------------------------- *)

let path_of_uri (uri : string) : string =
  let p =
    if String.length uri >= 7 && String.sub uri 0 7 = "file://"
    then String.sub uri 7 (String.length uri - 7) else uri
  in
  let b = Buffer.create (String.length p) in
  let n = String.length p in
  let rec go i =
    if i >= n then ()
    else if p.[i] = '%' && i + 2 < n then
      (match int_of_string_opt ("0x" ^ String.sub p (i + 1) 2) with
       | Some c -> Buffer.add_char b (Char.chr c); go (i + 3)
       | None -> Buffer.add_char b '%'; go (i + 1))
    else (Buffer.add_char b p.[i]; go (i + 1))
  in
  go 0;
  Buffer.contents b

(* file:// URI of an absolute path, percent-encoding every byte outside
   RFC 3986's unreserved set (and '/'), as VS Code does. *)
let uri_of_path (path : string) : string =
  let b = Buffer.create (String.length path + 8) in
  Buffer.add_string b "file://";
  String.iter (fun c ->
    match c with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' | '/' ->
        Buffer.add_char b c
    | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c))) path;
  Buffer.contents b

(* ---- documents ---------------------------------------------------------- *)

type doc = { text : string; lines : string array; analysis : Analysis.t }

let docs : (string, doc) Hashtbl.t = Hashtbl.create 8

(* Lines of a file a range points into, for UTF-16 conversion: an open
   document's text, else the file on disk (an included file). *)
let lines_of_file (path : string) : string array =
  let open_doc =
    Hashtbl.fold (fun uri d acc ->
      if acc = None && path_of_uri uri = path then Some d.lines else acc) docs None
  in
  match open_doc with
  | Some l -> l
  | None ->
      (try Analysis.lines_of (In_channel.with_open_bin path In_channel.input_all)
       with _ -> [||])

let json_range (lines : string array) (r : Analysis.range) : J.t =
  let ch l c =
    if !utf8_positions then c
    else utf16_of_byte (if l < Array.length lines then lines.(l) else "") c
  in
  let pos l c = `Assoc [ ("line", `Int l); ("character", `Int (ch l c)) ] in
  `Assoc [ ("start", pos r.l0 r.c0); ("end", pos r.l1 r.c1) ]

let publish uri lines (diags : Analysis.diagnostic list) =
  notify "textDocument/publishDiagnostics"
    (`Assoc [ ("uri", `String uri);
              ("diagnostics",
               `List (List.map (fun (d : Analysis.diagnostic) ->
                 `Assoc [ ("range", json_range lines d.range);
                          ("severity",
                           `Int (match d.severity with
                                 | Error -> 1 | Warning -> 2));
                          ("source", `String "mcaml");
                          ("message", `String d.message) ]) diags)) ])

let update uri text =
  let analysis =
    try Analysis.analyze ~path:(path_of_uri uri) text
    with e ->
      (* analyze catches compiler errors itself; this is a last resort
         so a bug never takes the server down. *)
      { Analysis.diagnostics =
          [ { range = { l0 = 0; c0 = 0; l1 = 0; c1 = 1 };
              message = "mcaml-lsp: analysis failed: " ^ Printexc.to_string e;
              severity = Error } ];
        occurrences = []; types = Hashtbl.create 1;
        toplevel = Hashtbl.create 1 }
  in
  let lines = Analysis.lines_of text in
  Hashtbl.replace docs uri { text; lines; analysis };
  publish uri lines analysis.diagnostics

(* ---- requests ------------------------------------------------------------ *)

let doc_uri params = U.to_string (U.member "uri" (U.member "textDocument" params))

let with_occurrence params k =
  let uri = doc_uri params in
  match Hashtbl.find_opt docs uri with
  | None -> `Null
  | Some d ->
      let p = U.member "position" params in
      let line = U.to_int (U.member "line" p) in
      let ch = U.to_int (U.member "character" p) in
      let character =
        if !utf8_positions || line < 0 || line >= Array.length d.lines then ch
        else byte_of_utf16 d.lines.(line) ch
      in
      (match Analysis.occurrence_at d.analysis ~line ~character with
       | None -> `Null
       | Some o -> k uri d o)

let hover params =
  with_occurrence params (fun _ d o ->
    match Analysis.hover d.analysis d.lines o with
    | None -> `Null
    | Some s ->
        `Assoc [ ("contents",
                  `Assoc [ ("kind", `String "markdown");
                           ("value", `String ("```mcaml\n" ^ s ^ "\n```")) ]);
                 ("range", json_range d.lines o.Analysis.orange) ])

let definition params =
  with_occurrence params (fun uri d o ->
    match Analysis.definition d.analysis o with
    | None -> `Null
    | Some (None, r) -> `Assoc [ ("uri", `String uri); ("range", json_range d.lines r) ]
    | Some (Some f, r) when f = path_of_uri uri ->
        `Assoc [ ("uri", `String uri); ("range", json_range d.lines r) ]
    | Some (Some f, r) ->
        (* an included file; Source_include made its path absolute
           (the document's own path is) *)
        `Assoc [ ("uri", `String (uri_of_path f));
                 ("range", json_range (lines_of_file f) r) ])

let initialize params =
  let encs =
    try
      List.map U.to_string
        (U.to_list (U.member "positionEncodings"
                      (U.member "general" (U.member "capabilities" params))))
    with _ -> []
  in
  utf8_positions := List.mem "utf-8" encs;
  `Assoc [
    ("capabilities",
     `Assoc [ ("positionEncoding",
               `String (if !utf8_positions then "utf-8" else "utf-16"));
              ("textDocumentSync",
               `Assoc [ ("openClose", `Bool true); ("change", `Int 1) ]);
              ("hoverProvider", `Bool true);
              ("definitionProvider", `Bool true) ]);
    ("serverInfo", `Assoc [ ("name", `String "mcaml-lsp");
                            ("version", `String "0.1.0") ]) ]

(* JSON-RPC error codes *)
let parse_error = -32700
let invalid_request = -32600
let method_not_found = -32601
let internal_error = -32603

let id_or_null_of fields =
  match List.assoc_opt "id" fields with
  | Some (`Int _ | `String _ as id) -> id
  | _ -> `Null

let handle shutdown (msg : J.t) =
  match msg with
  | `Assoc fields ->
      let id = try List.assoc "id" fields with Not_found -> `Null in
      let id_ok = match id with `Int _ | `String _ | `Null -> true | _ -> false in
      let params = try List.assoc "params" fields with Not_found -> `Null in
      (match List.assoc_opt "method" fields with
       | Some (`String meth) when id_ok ->
           (try
              match meth with
              | "initialize" -> respond id (initialize params)
              | "shutdown" -> shutdown := true; respond id `Null
              | "exit" -> exit (if !shutdown then 0 else 1)
              | "textDocument/didOpen" ->
                  let td = U.member "textDocument" params in
                  update (U.to_string (U.member "uri" td))
                    (U.to_string (U.member "text" td))
              | "textDocument/didChange" ->
                  (* full sync: the last change holds the whole text *)
                  (match List.rev (U.to_list (U.member "contentChanges" params)) with
                   | c :: _ -> update (doc_uri params)
                                 (U.to_string (U.member "text" c))
                   | [] -> ())
              | "textDocument/didClose" ->
                  let uri = doc_uri params in
                  Hashtbl.remove docs uri;
                  publish uri [||] []
              | "textDocument/hover" -> respond id (hover params)
              | "textDocument/definition" -> respond id (definition params)
              | _ ->
                  (* unknown request: MethodNotFound; notifications ignored *)
                  if id <> `Null then
                    respond_error id method_not_found ("unsupported method " ^ meth)
            with
            | U.Type_error (m, _) ->
                if id <> `Null then respond_error id invalid_request ("invalid params: " ^ m)
            | e ->
                prerr_endline ("mcaml-lsp: " ^ meth ^ ": " ^ Printexc.to_string e);
                if id <> `Null then respond_error id internal_error (Printexc.to_string e))
       | Some (`String _) ->
           respond_error `Null invalid_request "invalid id"
       | _ ->
           (* a response from the client (no method) is ignored *)
           if List.mem_assoc "result" fields || List.mem_assoc "error" fields
           then ()
           else respond_error (id_or_null_of fields) invalid_request "missing method")
  | _ -> respond_error `Null invalid_request "request is not a JSON object"

let () =
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true;
  let shutdown = ref false in
  let rec loop () =
    (match read_message () with
     | Eof -> exit (if !shutdown then 0 else 1)
     | Bad_header why -> respond_error `Null parse_error why
     | Msg body ->
         (match J.from_string body with
          | exception _ -> respond_error `Null parse_error "invalid JSON"
          | msg -> handle shutdown msg));
    loop ()
  in
  loop ()
