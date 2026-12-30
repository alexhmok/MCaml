(* desugar.ml — rewrite surface forms into the core language.

   Runs right after parsing, before alpha. Afterwards the program holds
   no [Ast.Sugar], no [TypeAlias] and no alias name in any type. Names
   the rewrites introduce start with `__`; none can capture a name the
   user wrote unless that name does too.

     if c then a                 if c then a else ()
     while c do b done           let rec __while () = if c then (b; __while())
                                 else () in __while()
     for i = hi downto lo do..   a counting-up `for` over hi - lo + 1 values,
                                 with `let i = hi - k` (both ends run)
     function p -> e | ..        fun (__fn) -> match __fn with ..
     { r with f = e }            match r with { f = _; g = __u_g } ->
                                 { f = e; g = __u_g }
     a @ b                       __append(a, b)
     a ^ b, s.[i]                String.cat(a, b), String.get@<N>(s, i): see
                                 builtins.ml
     printf "%d" a               the same call, or a function of what is missing
     r.f a ..                    let f = r.f in f a ..
     Node (l, v, r)              the constructor's three fields, when its
                                 declaration has three; patterns likewise
     let f (x : unit) = ..       let f () = let x = () in ..
     x |> f a, f a @@ x          f a x
     let () = e in b             (e : unit); b
     let (x : t) = e in b        let x = (e : t) in b
     let () = e, let _ = e       at the top level: statements of one
                                 function, `__main`, in source order
     assert e                    if e then () else <run __assert<N>>
     a land b, ..                arithmetic for constant shifts and
                                 2^k - 1 masks, else __land(a, b), ..
     lnot a                      -1 - a
     ( + ) a b                   a + b
     ( + ) a, ( + )              fun __r -> a + __r, fun __l __r -> __l + __r
     let f = fun x y -> e        let f x y = e, and `function` likewise; at
                                 the top level and after `rec`
     pattern [p; q]              p :: q :: []

   The helpers called above come from [prelude], and `option` from
   [option_decl]; each is added only to a program that uses it, so any
   other program compiles exactly as before. *)

open Ast

(* Bitwise operators work on 32-bit two's complement. The scoreboard has
   no such operation, but `/` and `%` are floor division and modulo, so
   `x / 2` is an arithmetic shift and `x % 2` the lowest bit, negative
   numbers included. In __land_go, w is the weight of the current bit; it
   wraps to -2^31 for bit 31 and then to 0, which ends the loop. *)
let prelude : (string * string list * string) list = [
  (* name, helpers it needs, source *)
  "__string_concat", [],
  "let rec __string_concat sep l =
     match l with [] -> \"\" | [x] -> x | h :: t -> h ^ sep ^ __string_concat sep t";
  "__array_init", [],
  "let __array_init (n : int) f =
     if n <= 0 then [||]
     else begin
       let a = Array.make n (f 0) in
       for i = 1 to n do a.(i) <- f i done;
       a
     end";
  "__array_copy", [],
  "let __array_copy a =
     let n = Array.length a in
     if n = 0 then [||]
     else begin
       let b = Array.make n a.(0) in
       for i = 1 to n do b.(i) <- a.(i) done;
       b
     end";
  "__array_fill", [],
  "let __array_fill a (first : int) (len : int) x =
     for i = first to first + len do a.(i) <- x done";
  "__array_iter", [],
  "let __array_iter f a =
     for i = 0 to Array.length a do (f a.(i) : unit) done";
  "__append", [],
  "let rec __append a b = match a with [] -> b | h :: t -> h :: __append t b";
  "__land_go", [],
  "let rec __land_go (a : int) (b : int) (w : int) (acc : int) : int =
     if w = 0 || a = 0 || b = 0 then acc
     else __land_go (a / 2) (b / 2) (w * 2) (acc + w * ((a % 2) * (b % 2)))";
  "__land", ["__land_go"],
  "let __land (a : int) (b : int) : int = __land_go a b 1 0";
  "__lor", ["__land"],
  "let __lor (a : int) (b : int) : int = a + b - __land a b";
  "__lxor", ["__land"],
  "let __lxor (a : int) (b : int) : int = a + b - 2 * __land a b";
  "__lsl", [],
  "let rec __lsl (a : int) (n : int) : int =
     if n <= 0 || a = 0 then a else __lsl (a * 2) (n - 1)";
  "__asr", [],
  "let rec __asr (a : int) (n : int) : int =
     if n <= 0 || a = 0 || a = -1 then a else __asr (a / 2) (n - 1)";
  "__lsr", ["__asr"],
  "let rec __lsr (a : int) (n : int) : int =
     if n <= 0 || a >= 0 then __asr a n
     else __asr (a / 2 + 1073741824 + 1073741824) (n - 1)";
]

(* The prelude functions behind library names. *)
let library_functions =
  [ "Array.init", "__array_init"; "Array.copy", "__array_copy";
    "Array.fill", "__array_fill"; "Array.iter", "__array_iter" ]

let option_decl =
  TypeDecl ("option", ["a"], [("None", []); ("Some", [TParam "a"])])

let bit_name = function
  | Land -> "land" | Lor -> "lor" | Lxor -> "lxor"
  | Lsl -> "lsl" | Lsr -> "lsr" | Asr -> "asr"

(* What the user wrote for a prelude function, for error messages. *)
let source_name (f : string) : string option =
  if f = "__append" then Some "@"
  else if f = "__string_concat" then Some "String.concat"
  else if List.exists (fun (_, g) -> g = f) library_functions then
    Some (fst (List.find (fun (_, g) -> g = f) library_functions))
  else if List.exists (fun (n, _, _) -> n = f) prelude then
    Some (String.sub f 2 (String.length f - 2))
  else None

let error fmt = Printf.ksprintf (fun m -> raise (Typing_core.Error m)) fmt

(* ---- state of one run --------------------------------------------------- *)

type env = {
  aliases : (string, string list * typ) Hashtbl.t;
  records : (string, (string * typ) list) Hashtbl.t;  (* by field name *)
  arity : (string, int) Hashtbl.t;                    (* every type name *)
  fields : (string, int) Hashtbl.t;                   (* every constructor *)
  mutable used : string list;       (* prelude functions *)
  mutable uses_option : bool;
  mutable tyvars : (string * typ) list;  (* 'a, 'b .. of this definition *)
}

(* ---- types -------------------------------------------------------------- *)

let rec subst (m : (string * typ) list) (t : typ) : typ =
  match t with
  | TParam p -> (match List.assoc_opt p m with Some t -> t | None -> t)
  | TList t -> TList (subst m t)
  | TArray t -> TArray (subst m t)
  | TRef t -> TRef (subst m t)
  | TArrStatic (t, n) -> TArrStatic (subst m t, n)
  | TMat (t, a, b) -> TMat (subst m t, a, b)
  | TTuple ts -> TTuple (List.map (subst m) ts)
  | TAdt (n, ts) -> TAdt (n, List.map (subst m) ts)
  | TFun (ps, r) -> TFun (List.map (subst m) ps, subst m r)
  | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TVar _ -> t

(* `string` and `char` are ordinary names, so a program may declare types
   of its own called that. *)
let named_builtin env = function
  | "string" when not (Hashtbl.mem env.arity "string") -> Some TString
  | "char" when not (Hashtbl.mem env.arity "char") -> Some TChar
  | _ -> None

(* Expand aliases. [seen] holds the aliases being expanded. A [TVar] is
   returned as is: its identity is what links a parameter to its type. *)
let rec expand env ?(seen = []) (t : typ) : typ =
  let go = expand env ~seen in
  match t with
  | TAdt (n, []) when named_builtin env n <> None ->
      Option.get (named_builtin env n)
  | TAdt (n, args) ->
      let args = List.map go args in
      (match Hashtbl.find_opt env.aliases n with
       | None ->
           if n = "option" then env.uses_option <- true;
           (match Hashtbl.find_opt env.arity n with
            | Some k when k <> List.length args ->
                error "type %s expects %d type argument(s), got %d" n k
                  (List.length args)
            | _ -> ());
           TAdt (n, args)
       | Some _ when List.mem n seen ->
           error "type %s is an alias of itself" n
       | Some (ps, body) ->
           if List.length ps <> List.length args then
             error "type %s expects %d type argument(s), got %d" n
               (List.length ps) (List.length args);
           subst (List.combine ps args) (expand env ~seen:(n :: seen) body))
  | TList t -> TList (go t)
  | TArray t -> TArray (go t)
  | TRef t -> TRef (go t)
  | TArrStatic (t, n) -> TArrStatic (go t, n)
  | TMat (t, a, b) -> TMat (go t, a, b)
  | TTuple ts -> TTuple (List.map go ts)
  | TFun (ps, r) -> TFun (List.map go ps, go r)
  | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TVar _ | TParam _ -> t

(* A type written in an expression. As in OCaml, 'a there is one unknown
   type for the whole top-level definition, which typing may solve. *)
let annotation env (t : typ) : typ =
  let t = expand env t in
  let rec check = function
    | TAdt (n, ts) ->
        (match Hashtbl.find_opt env.arity n with
         | None -> error "unknown type '%s'" n
         | Some k when k <> List.length ts ->
             error "type %s expects %d type argument(s), got %d" n k
               (List.length ts)
         | Some _ -> List.iter check ts)
    | TList t | TArray t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
        check t
    | TTuple ts -> List.iter check ts
    | TFun (ts, r) -> List.iter check (r :: ts)
    | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TVar _ | TParam _ -> () in
  check t;
  let rec names acc = function
    | TParam p -> if List.mem p acc then acc else p :: acc
    | TList t | TArray t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
        names acc t
    | TTuple ts | TAdt (_, ts) -> List.fold_left names acc ts
    | TFun (ps, r) -> List.fold_left names acc (r :: ps)
    | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TVar _ -> acc in
  match names [] t with
  | [] -> t
  | ps ->
      List.iter (fun p ->
        if not (List.mem_assoc p env.tyvars) then
          env.tyvars <- (p, Typing_unify.named_tvar p) :: env.tyvars) ps;
      subst env.tyvars t

(* ---- bitwise operators -------------------------------------------------- *)

let wrap32 n =
  let n = n land 0xFFFFFFFF in
  if n >= 0x80000000 then n - 0x100000000 else n

let fold_bit op a b =
  let u x = x land 0xFFFFFFFF in
  match op with
  | Land -> a land b
  | Lor -> a lor b
  | Lxor -> a lxor b
  | Lsl -> if b <= 0 then a else if b > 31 then 0 else wrap32 (a lsl b)
  | Asr -> if b <= 0 then a else a asr min b 31
  | Lsr -> if b <= 0 then a else if b > 31 then 0 else wrap32 (u a lsr b)

(* k when [m] = 2^k - 1, for a modulus 2^k that fits in an int32 *)
let mask_bits m =
  let rec go k = if k > 30 then None
    else if m = (1 lsl k) - 1 then Some k else go (k + 1) in
  go 0

let use env f =
  let rec add f =
    if not (List.mem f env.used) then begin
      let (_, needs, _) = List.find (fun (n, _, _) -> n = f) prelude in
      List.iter add needs;
      env.used <- f :: env.used
    end in
  add f

(* A library name stands for its function from now on. *)
let library env f =
  match List.assoc_opt f library_functions with
  | Some g -> use env g; Srcloc.rename_use ~src:f g
  | None -> f

let bit env op a b =
  let call () =
    let f = "__" ^ bit_name op in
    use env f; App (f, [a; b]) in
  let asr_const n =
    if n <= 30 then BinOp (Div, a, Int (1 lsl n))
    else BinOp (Div, BinOp (Div, a, Int (1 lsl 30)), Int 2) in
  match op, strip_loc a, strip_loc b with
  | _, Int x, Int y -> Int (fold_bit op (wrap32 x) (wrap32 y))
  | Land, _, Int m when mask_bits m <> None -> BinOp (Mod, a, Int (m + 1))
  | Land, Int m, _ when mask_bits m <> None -> BinOp (Mod, b, Int (m + 1))
  | (Lsl | Lsr), _, Int n when n > 31 -> BinOp (Mult, a, Int 0)
  | Lsl, _, Int n when n > 0 -> BinOp (Mult, a, Int (wrap32 (1 lsl n)))
  | Asr, _, Int n when n > 0 -> asr_const n
  | Lsr, _, Int n when n > 1 -> BinOp (Mod, asr_const n, Int (1 lsl (32 - n)))
  | _ -> call ()

(* ---- expressions -------------------------------------------------------- *)

let note_ctor env c = if c = "None" || c = "Some" then env.uses_option <- true

let check_text s =
  if not (String.is_valid_utf_8 s) then error "this string is not valid UTF-8"

let rec pattern env (p : pattern) : pattern =
  let r = pattern env in
  match p with
  | PWild | PVar _ | PInt _ | PChar _ | PNil -> p
  | PStr s -> check_text s; p
  | PCtor (c, ps) when c = list_ctor ->
      List.fold_right (fun p l -> PCons (p, l)) (List.map r ps) PNil
  | PCtor (c, ps) ->
      note_ctor env c;
      let ps =
        match ps, Hashtbl.find_opt env.fields c with
        | [ PTuple ps ], Some n when n > 1 -> ps
        | [ PWild ], Some n when n > 1 -> List.init n (fun _ -> PWild)
        | _ -> ps in
      PCtor (c, List.map r ps)
  | PTuple ps -> PTuple (List.map r ps)
  | POr ps -> POr (List.map r ps)
  | PRecord fs ->
      (* `{ x; _ }`: fields may be left out anyway. *)
      (match List.filter (fun (f, p) -> not (f = "_" && p = PWild)) fs with
       | [] -> error "a record pattern names at least one field: `_` alone \
                      matches any value"
       | fs -> PRecord (List.map (fun (f, p) -> (f, r p)) fs))
  | PCons (a, b) -> let a = r a in PCons (a, r b)
  | PAs (p, x) -> PAs (r p, x)
  | PAnnot (p, t) -> let t = annotation env t in PAnnot (r p, t)

(* A lone parameter of type unit is no parameter: `f ()` passes nothing. *)
let no_unit_param ps body =
  match ps with
  | [ (x, TUnit) ] ->
      ([], if x = "_" || x = "__unit" then body else Let (x, Unit, body))
  | _ -> (ps, body)

(* The first name of [fs] that appears twice. *)
let rec dup = function
  | [] -> None
  | x :: rest -> if List.mem x rest then Some x else dup rest

let update env (r : expr) (fs : (string * expr) list) : expr =
  let f0 = fst (List.hd fs) in
  let decl =
    match Hashtbl.find_opt env.records f0 with
    | Some d -> d
    | None -> error "unknown record field %s" f0 in
  List.iter (fun (f, _) ->
    if not (List.mem_assoc f decl) then
      error "field %s does not belong to the same record type as %s" f f0) fs;
  (match dup (List.map fst fs) with
   | Some f -> error "{ ... with ... } sets field %s twice" f
   | None -> ());
  let kept = List.filter (fun (f, _) -> not (List.mem_assoc f fs)) decl in
  let saved f = "__u_" ^ f in
  Match (r,
    [ (PRecord (List.map (fun (f, _) -> (f, PWild)) fs
                @ List.map (fun (f, _) -> (f, PVar (saved f))) kept),
       Record (fs @ List.map (fun (f, _) -> (f, Var (saved f))) kept)) ])

let downto_ i hi lo body =
  let loop hi n = For ("__k", Int 0, n,
                       Let (i, BinOp (Sub, hi, Var "__k"), body)) in
  match strip_loc hi, strip_loc lo with
  | (Int h as hi), Int l -> loop hi (Int (h - l + 1))
  | _ ->
      Let ("__hi", hi,
        Let ("__lo", lo,
          loop (Var "__hi")
            (BinOp (Add, BinOp (Sub, Var "__hi", Var "__lo"), Int 1))))

(* Does [e] plainly end in a unit form? A type variable cannot stand for
   unit, so a function whose return type is left out gets it here. *)
let rec ends_in_unit (e : expr) : bool =
  match e with
  | Unit | Command _ | RefSet _ | For _ | IndexSet1 _ | FieldSet _
  | Sugar (IfThen _ | While _ | Downto _) -> true
  | Annot (_, TUnit) -> true
  | App (f, _) when f = Builtins.print_format
                    || String.starts_with ~prefix:"Stdlib.print_" f -> true
  | Sugar (Assert (_, c)) -> strip_loc c <> Bool false
  | Loc (_, e) | Let (_, _, e) | Seq (_, e) | LetFun (_, _, e) | When (_, e)
  | LetAnd (_, e) ->
      ends_in_unit e
  | If (_, a, b) -> ends_in_unit a || ends_in_unit b
  | Match (_, arms) -> List.exists (fun (_, b) -> ends_in_unit b) arms
  | _ -> false

let return_type env t body =
  match t with
  | TVar { contents = None } when ends_in_unit body -> TUnit
  | t -> annotation env t

(* [f] given one more argument, the last. *)
let rec apply_last f x =
  match strip_loc f with
  | Apply (g, es) -> Apply (g, es @ [x])
  | Sugar (AppRight (g, y)) -> apply_last (apply_last g y) x
  | g -> Apply (g, [x])

(* The failed branch of an assertion leaves the function through its file
   `__assert<N>` (see assertion.ml). *)
let assert_ loc (c : expr) : expr =
  let fail = Loc (loc, Command (Assertion.fail_command loc)) in
  match strip_loc c with
  | Bool false -> Seq (fail, App (Assertion.absurd, []))
  | _ -> If (c, Unit, fail)

(* What can stand in `( + )`: the type of its operands where that is
   fixed, and what it means when applied to them. *)
type operator =
  | One of typ option * (expr -> expr)
  | Two of typ option * (expr -> expr -> expr)

let operators : (string * operator) list =
  let bin t s op = (s, Two (t, fun a b -> BinOp (op, a, b))) in
  let bit s op = (s, Two (Some TInt, fun a b -> Sugar (Bit (op, a, b)))) in
  let int = bin (Some TInt) and float = bin (Some TFloat)
  and bool = bin (Some TBool) and any = bin None in
  [ int "+" Add; int "-" Sub; int "*" Mult; int "/" Div; int "%" Mod;
    int "mod" Mod; float "+." FAdd; float "-." FSub; float "*." FMult;
    float "/." FDiv; any "=" Eq; any "<>" Neq; any "!=" Neq; any "<" Lt;
    any ">" Gt; any "<=" Leq; any ">=" Geq; bool "&&" And; bool "||" Or;
    bit "land" Land; bit "lor" Lor; bit "lxor" Lxor; bit "lsl" Lsl;
    bit "lsr" Lsr; bit "asr" Asr;
    "@", Two (None, fun a b -> Sugar (Append (a, b)));
    "^", Two (Some TString, fun a b -> Sugar (Concat (a, b)));
    "|>", Two (None, fun a f -> Sugar (Pipe (a, f)));
    "@@", Two (None, fun f a -> Sugar (AppRight (f, a)));
    "!", One (None, fun a -> Deref a);
    ":=", Two (None, fun a b -> RefSet (a, b));
    "lnot", One (Some TInt, fun a -> Sugar (Lnot a));
    "~-", One (Some TInt, fun a -> BinOp (Sub, Int 0, a));
    "~-.", One (Some TFloat, fun a -> BinOp (FSub, Float 0.0, a)) ]

(* The operator [op] given the arguments [es]; still to be desugared. *)
let apply_operator op (es : expr list) : expr =
  let app e = function [] -> e | es -> Apply (e, es) in
  let operand t = match t with Some t -> t | None -> TVar (ref None) in
  match List.assoc op operators, es with
  | Two (_, k), a :: b :: rest -> app (k a b) rest
  | Two (t, k), [ a ] ->
      Let ("__l", a, Lambda ([ ("__r", operand t) ], k (Var "__l") (Var "__r")))
  | Two (t, k), [] ->
      Lambda ([ ("__l", operand t); ("__r", operand t) ],
              k (Var "__l") (Var "__r"))
  | One (_, k), a :: rest -> app (k a) rest
  | One (t, k), [] -> Lambda ([ ("__l", operand t) ], k (Var "__l"))

(* `( && ) a b` evaluates b only if it decides, but `b |> ( && ) a` has
   b's value before. *)
let is_logical f =
  let op f = match strip_loc f with
    | Sugar (Operator ("&&" | "||")) -> true | _ -> false in
  match strip_loc f with Apply (f, [ _ ]) -> op f | _ -> op f

let is_open = function TVar { contents = None } -> true | _ -> false

(* `let f : t = fun ..` ([ps] is [value_param]) as parameters, return type
   and body. The types come from [t], where it is given; further `fun`s
   are taken in only if [t] has parameters left for them. *)
let rec value_fun env ps t body =
  match ps, strip_loc body with
  (* `= (fun x -> .. : t)` *)
  | [ (p, _) ], Annot (e, t') when p = value_param && is_open t ->
      value_fun env ps t' e
  | _ -> split_value_fun env ps t body

and split_value_fun env ps t body =
  match ps with
  | [ (p, _) ] when p = value_param ->
      let t = annotation env t in
      let split e =
        match e with
        | Loc (l, e') ->
            (match e' with
             | Lambda (ps, b) -> Some (ps, b)
             | Sugar (Function arms) ->
                 Some ([ ("__fn", TVar (ref None)) ],
                       Loc (l, Match (Var "__fn", arms)))
             | _ -> None)
        | Lambda (ps, b) -> Some (ps, b)
        | Sugar (Function arms) ->
            Some ([ ("__fn", TVar (ref None)) ], Match (Var "__fn", arms))
        | _ -> None in
      let given (x, own) t =
        if is_open own then (x, t)
        else
          (* 'a in either is the same unknown, so unify, not compare. *)
          Srcloc.at_name x (fun () ->
            let own = annotation env own in
            (try Typing_unify.unify own t
             with Typing_unify.Unify_fail _ | Typing_core.Error _ ->
               error "this parameter has another type than in the type given \
                      to the function");
            (x, own)) in
      (* [ts]: parameter types not yet used, [r]: what comes after them *)
      let rec go ts r e =
        match ts, split e with
        | [], _ | _, None -> ([], (if ts = [] then r else TFun (ts, r)), e)
        | _, Some (ps, b) ->
            let rec take ps ts r =
              match ps, ts, r with
              | [], _, _ -> ([], ts, r)
              | p :: ps, t :: ts, r ->
                  let p = given p t in
                  let ps, ts, r = take ps ts r in (p :: ps, ts, r)
              | _, [], TFun (ts, r) when ts <> [] -> take ps ts r
              | _ -> error "the function takes more arguments than the type \
                            given to it" in
            let ps, ts, r = take ps ts r in
            let ps', r, b = go ts r b in
            (ps @ ps', r, b) in
      (match t, split body with
       | t, Some (ps, b) when is_open t -> (ps, t, b)
       | TFun ([], r), Some ([], b) -> ([], r, b)
       | TFun (ts, r), _ -> go (if ts = [] then [ TUnit ] else ts) r body
       | _ -> error "the value is a function, but the type given to it is not")
  | _ -> (ps, t, body)

(* A function of the compiler's, by the name the user wrote: one that can
   fail gets the number of its failure here. *)
let builtin env (f : string) : string =
  if f = "int_of_string_opt" || f = "Stdlib.int_of_string_opt" then
    env.uses_option <- true;
  if f = "String.concat" then begin
    use env "__string_concat";
    Srcloc.rename_use ~src:f "__string_concat"
  end
  else if Builtins.is_format f then
    error "%s needs its format right after it, written out as a string" f
  else
    match List.assoc_opt f Builtins.failing with
    | None -> f
    | Some kind ->
        let loc = Option.value (Srcloc.loc_of_name f) ~default:Srcloc.none in
        Srcloc.rename_use ~src:f
          (Printf.sprintf "%s@%d" f (Assertion.register (String kind) loc))

let rec ex env (e : expr) : expr =
  let r = ex env in
  let params = List.map (fun (p, t) -> (p, annotation env t)) in
  let arm (p, b) = let p = pattern env p in (p, r b) in
  match e with
  | Loc (l, e) -> Srcloc.with_loc l (fun () -> Loc (l, r e))
  | Var x -> note_ctor env x; Var (builtin env (library env x))
  | Str s -> check_text s; e
  | Int _ | Float _ | Bool _ | Char _ | Selector _ | Coord _
  | Command _ | Unit | Nil -> e
  | App (f, es) -> note_ctor env f; App (builtin env (library env f), List.map r es)
  | Apply (f, es)
    when (match strip_loc f with Sugar (Operator _) -> true | _ -> false) ->
      (match strip_loc f with
       | Sugar (Operator op) -> r (apply_operator op es)
       | _ -> assert false)
  | Apply (f, es)
    when (match strip_loc f with Var f -> Builtins.is_format f | _ -> false) ->
      (match strip_loc f, es with
       | Var f, fmt :: args -> format env f fmt args
       | _ -> assert false)
  | Apply (f, es) ->
      let es' = List.map r es in
      (match strip_loc f with
       | Var c when c <> "" && c.[0] >= 'A' && c.[0] <= 'Z'
                 && not (String.contains c '.') ->   (* Array.make is a function *)
           note_ctor env c;
           (match es' with
            | [ e ] ->
                (match strip_loc e, Hashtbl.find_opt env.fields c with
                 | Tuple es, Some n when n > 1 -> App (c, es)
                 | _ -> App (c, es'))
            | _ ->
                error "constructor %s takes one argument in parentheses: \
                       write `%s (a, b)`, not `%s a b`" c c c)
       | Field (a, fld) ->
           let e = call_field (r a) fld (match es with [Unit] -> [] | _ -> es') in
           (match f with Loc (l, _) -> Loc (l, e) | _ -> e)
       | _ -> Apply (r f, es'))
  | BinOp (op, a, b) -> let a = r a in BinOp (op, a, r b)
  | Let (x, a, b) -> let a = r a in Let (x, a, r b)
  | If (c, a, b) -> let c = r c in let a = r a in If (c, a, r b)
  | Seq (a, b) -> let a = r a in Seq (a, r b)
  | Array es -> Array (List.map r es)
  | Index1 (a, i) -> let a = r a in Index1 (a, r i)
  | IndexSet1 (a, i, v) -> let a = r a in let i = r i in IndexSet1 (a, i, r v)
  | FieldSet (a, f, v) -> let a = r a in FieldSet (a, f, r v)
  | Ref a -> Ref (r a)
  | Deref a -> Deref (r a)
  | RefSet (a, b) -> let a = r a in RefSet (a, r b)
  | For (i, lo, hi, b) -> let lo = r lo in let hi = r hi in For (i, lo, hi, r b)
  | Cons (a, b) -> let a = r a in Cons (a, r b)
  | Region (tr, a) -> Region (tr, r a)
  | Match (s, [ (PAnnot (PWild, TUnit), b) ])
    when (match b with When _ -> false | _ -> true) ->
      let s = r s in Seq (Annot (s, TUnit), r b)
  | Match (s, [ (PAnnot (PVar x, t), b) ])
    when (match b with When _ -> false | _ -> true) ->
      let s = r s in let t = annotation env t in Let (x, Annot (s, t), r b)
  | Match (s, arms) -> let s = r s in Match (s, List.map arm arms)
  | Annot (e, t) -> let t = annotation env t in Annot (r e, t)
  | LetAnd (bs, b) ->
      let bs = List.map (function
        | BPat (p, e) -> let p = pattern env p in BPat (p, r e)
        | BFun (n, ps, t, b) ->
            let ps, t, b = value_fun env ps t b in
            let t = return_type env t b in
            let ps, b = no_unit_param (params ps) b in
            BFun (n, ps, t, r b)) bs in
      LetAnd (bs, r b)
  | Tuple es -> Tuple (List.map r es)
  | Record fs -> Record (List.map (fun (f, v) -> (f, r v)) fs)
  | Field (a, f) -> Field (r a, f)
  | Lambda (ps, b) ->
      let ps, b = no_unit_param (params ps) b in Lambda (ps, r b)
  | Closure (f, es) -> Closure (f, List.map r es)
  | When (g, b) -> let g = r g in When (g, r b)
  | LetFun (rc, fs, b) ->
      let fs = List.map (fun (n, ps, t, b) ->
        let ps, t, b = value_fun env ps t b in
        let t = return_type env t b in
        let ps, b = no_unit_param (params ps) b in
        (n, ps, t, r b)) fs in
      LetFun (rc, fs, r b)
  | Sugar s ->
      (match s with
       | IfThen (c, a) -> let c = r c in If (c, r a, Unit)
       | While (c, b) ->
           let c = r c in
           let again = App ("__while", []) in
           LetFun (true,
             [ ("__while", [], TUnit, If (c, Seq (r b, again), Unit)) ], again)
       | Downto (i, hi, lo, b) ->
           let hi = r hi in let lo = r lo in downto_ i hi lo (r b)
       | Update (a, fs) ->
           let a = r a in
           update env a (List.map (fun (f, v) -> (f, r v)) fs)
       | Function arms ->
           Lambda ([ ("__fn", TVar (ref None)) ],
                   Match (Var "__fn", List.map arm arms))
       | Concat (a, b) -> let a = r a in App ("String.cat", [a; r b])
       | Append (a, b) ->
           use env "__append";
           let a = r a in App ("__append", [a; r b])
       | Bit (op, a, b) -> let a = r a in bit env op a (r b)
       | Operator op -> r (apply_operator op [])
       | Lnot a -> BinOp (Sub, Int (-1), r a)
       | (Pipe (x, f) | AppRight (f, x)) when is_logical f ->
           r (Let ("__x", x, apply_last f (Var "__x")))
       | Pipe (x, f) | AppRight (f, x) -> r (apply_last f x)
       | Assert (l, c) -> assert_ l (r c))

(* printf / sprintf: `App (f, Str format :: arguments)`, all of them; with
   some missing, a function that takes those. *)
and format env f fmt args =
  let s = match strip_loc fmt with Str s -> s | _ -> ignore (builtin env f); "" in
  check_text s;
  let holes = Builtins.holes (Builtins.parse_format s) in
  let given = List.length args and wanted = List.length holes in
  if given > wanted then
    error "this format takes %d argument(s), but %d are given" wanted given;
  let args = List.map (ex env) args in
  if given = wanted then App (f, Str s :: args)
  else
    let name i = Printf.sprintf "__f%d" i in
    let missing =
      List.filteri (fun i _ -> i >= given) holes
      |> List.mapi (fun i h -> (name (given + i), Builtins.hole_typ h)) in
    let call = App (f, Str s :: List.init wanted (fun i -> Var (name i))) in
    List.fold_right (fun (i, a) e -> Let (name i, a, e))
      (List.mapi (fun i a -> (i, a)) args) (Lambda (missing, call))

and call_field a f es =
  (* Named after the field for messages, unless an argument
     means some other [f]. *)
  let rec mentions e =
    match strip_loc e with
    | Var x -> x = f
    | App (g, es) -> g = f || List.exists mentions es
    | e -> List.exists mentions (sub_exprs e) in
  let g = if List.exists mentions es then "__" ^ f else f in
  Let (g, Field (a, f), App (g, es))

(* ---- definitions -------------------------------------------------------- *)

let rec def env (d : def) : def =
  let ty = expand env in
  env.tyvars <- [];
  match d with
  | Val (n, e) -> Val (n, ex env e)
  | Do (p, e) -> Do (pattern env p, ex env e)
  | Fun (n, ps, t, b) ->
      Srcloc.at_name n @@ fun () ->
      let ps, t, b = value_fun env ps t b in
      let ps, b = no_unit_param (List.map (fun (p, t) -> (p, annotation env t)) ps) b in
      Fun (n, ps, return_type env t b, ex env b)
  | TypeDecl (n, ps, cs) ->
      Srcloc.at_name n @@ fun () ->
      TypeDecl (n, ps, List.map (fun (c, ts) -> (c, List.map ty ts)) cs)
  | RecordDecl (n, ps, fs) ->
      Srcloc.at_name n @@ fun () ->
      RecordDecl (n, ps, List.map (fun (f, t) -> (f, ty t)) fs)
  | TypeAlias (n, ps, t) ->
      (* Aliases are gone from every other declaration by now; here only
         check that this one means something, used or not. *)
      Srcloc.at_name n @@ fun () ->
      if n = "" || not ((n.[0] >= 'a' && n.[0] <= 'z') || n.[0] = '_') then
        error "type name '%s' must start with a lowercase letter" n;
      (match dup ps with
       | Some p -> error "duplicate type parameter '%s in declaration of %s" p n
       | None -> ());
      let rec check = function
        | TAdt (m, []) when named_builtin env m <> None -> ()
        | TAdt (m, ts) ->
            (match Hashtbl.find_opt env.arity m with
             | None -> error "type %s: unknown type '%s'" n m
             | Some k when k <> List.length ts ->
                 error "type %s expects %d type argument(s), got %d" m k
                   (List.length ts)
             | Some _ -> List.iter check ts)
        | TParam p ->
            if not (List.mem p ps) then error "unbound type variable '%s" p
        | TList t | TArray t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
            check t
        | TTuple ts -> List.iter check ts
        | TFun (ts, r) -> List.iter check (r :: ts)
        | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TVar _ -> () in
      check t;
      ignore (ty (TAdt (n, List.map (fun p -> TParam p) ps)));
      d
  | TypeRec ds -> TypeRec (List.map (def env) ds)

let parse_prelude env (src : string) : def =
  match Parser.prog Lexer.read (Lexing.from_string src) with
  | [d] -> def env (strip_locs_def d)
  | _ -> assert false

let rec without_aliases (ds : def list) : def list =
  List.concat_map (function
    | TypeAlias _ -> []
    | TypeRec ds ->
        (match without_aliases ds with [] -> [] | ds -> [TypeRec ds])
    | d -> [d]) ds

(* The top-level `let () = e` and `let _ = e` as one function, which
   `__globals_init` ends by running (main.ml). *)
let main_name = "__main"

let gather_main (ds : def list) : def list =
  let stmts, ds =
    List.partition_map (function Do (p, e) -> Left (p, e) | d -> Right d) ds in
  if stmts = [] then ds
  else
    let typed (p, e) =
      match p with PAnnot (_, t) -> Annot (e, t) | _ -> e in
    ds @ [ Fun (main_name, [], TUnit,
                List.fold_right (fun s b -> Seq (typed s, b)) stmts Unit) ]

(* [each] maps the rewriting over the definitions; the driver passes one
   that collects the first error of every definition. *)
let run ?(each = fun f ds -> List.map f ds) (program : program) : program =
  let env = { aliases = Hashtbl.create 8; records = Hashtbl.create 8;
              arity = Hashtbl.create 8; fields = Hashtbl.create 16; used = []; uses_option = false; tyvars = [] } in
  let own_option = ref false in
  Assertion.reset ();
  let rec declare = function
    | TypeDecl (n, ps, cs) ->
        Hashtbl.replace env.arity n (List.length ps);
        List.iter (fun (c, ts) ->
          Hashtbl.replace env.fields c (List.length ts)) cs;
        if n = "option"
           || List.exists (fun (c, _) -> c = "None" || c = "Some") cs then
          own_option := true
    | RecordDecl (n, ps, fs) ->
        Hashtbl.replace env.arity n (List.length ps);
        if n = "option" then own_option := true;
        List.iter (fun (f, _) -> Hashtbl.replace env.records f fs) fs
    | TypeAlias (n, ps, t) ->
        if Hashtbl.mem env.arity n then
          Srcloc.at_name n (fun () ->
            error "duplicate type declaration: %s" n);
        Hashtbl.replace env.arity n (List.length ps);
        if n = "option" then own_option := true;
        Hashtbl.replace env.aliases n (ps, t)
    | TypeRec ds -> List.iter declare ds
    | Fun _ | Val _ | Do _ -> () in
  List.iter declare program;
  (* A type declared after an alias of the same name. *)
  let rec clash = function
    | TypeDecl (n, _, _) | RecordDecl (n, _, _) when Hashtbl.mem env.aliases n ->
        Srcloc.at_name n (fun () -> error "duplicate type declaration: %s" n)
    | TypeRec ds -> List.iter clash ds
    | _ -> () in
  List.iter clash program;
  if not !own_option then Hashtbl.replace env.arity "option" 1;
  let program = gather_main (without_aliases (each (def env) program)) in
  let helpers =
    List.filter_map (fun (n, _, src) ->
      if List.mem n env.used then Some (parse_prelude env src) else None) prelude in
  List.iter (fun f ->
    Option.iter (Hashtbl.replace Typing_core.shown_as f) (source_name f))
    env.used;
  (if env.uses_option && not !own_option then [option_decl] else [])
  @ helpers @ program
