# MCaml language specification

This document states what an MCaml program means: its syntax, its
static rules, how it evaluates, and the runtime contract the compiled
`.mcfunction` files keep with Minecraft. It consolidates rules that
were spread over `CLAUDE.md`, `README.md`, `TODO.md`, `DYNMEM_PLAN.md`
and code comments. It describes the compiler as of December 2026
(branch `main`); where the code and older docs disagree, the code wins
and the disagreement is listed in [Discrepancies](#22-discrepancies).

**Every rule cites the test that pins it.** A rule no test pins is
marked *unpinned* and collected in [Unpinned rules](#21-unpinned-rules).
If you change a rule, change its test in the same commit.

### Citation key

| Tag | Test | Checker / runner |
| --- | --- | --- |
| `S:name` | function `name` in `scripts/tests/mc_test_suite.mcaml` | `tools/sim_check_suite.py` |
| `D:name` | `scripts/tests/mc_test_suite_phase_d.mcaml` | `tools/sim_check_phase_d.py` |
| `E:name` | `scripts/tests/mc_test_suite_phase_e.mcaml` | `tools/sim_check_phase_e.py` |
| `E-rej:name` | entry `name` of `REJECTS` in `tools/sim_check_phase_e.py` | same |
| `P:name` | `scripts/tests/spec_pins.mcaml` (written for this spec) | `tools/sim_check_spec.py` |
| `P-rej:name` | entry `name` of `REJECTS` in `tools/sim_check_spec.py` | same |
| `P-abi:…` | `check_abi` in `tools/sim_check_spec.py` | same |
| `C:label` | entry `label` of `BROKEN` in `tools/verify_canary.py` | same |
| `ST:Sn` / `ST2:Un` | check `Sn` in `scripts/tests/stress_test.mcaml` / `Un` in `stress_test_2.mcaml` | `sim_check_stress.py` / `sim_check_stress2.py` |
| `PA:name` | `scripts/tests/test_partial_app.mcaml` | `tools/sim_check_partial_app.py` |
| `CF:name` | `scripts/tests/test_closure_flow.mcaml` | `tools/sim_check_closure_flow.py` |
| `RG:name` | `scripts/tests/regression_optimizer_closures.mcaml` | `tools/sim_check_regression.py` |
| `NR:name` | `scripts/tests/test_nested_ref.mcaml` | `tools/sim_check_nested_ref.py` |
| `SX:name` | `scripts/tests/test_syntax.mcaml` | `tools/sim_check_syntax.py` |
| `AR:name` | `scripts/tests/test_arrays.mcaml` | `tools/sim_check_arrays.py` |
| `MU:name` | `scripts/tests/test_mutable.mcaml` | `tools/sim_check_mutable.py` |
| `OF:name` | `scripts/tests/test_ocaml_functions.mcaml` | `tools/sim_check_ocaml_functions.py` |
| `EV:name` | function `t_name` of `scripts/tests/test_everyday_syntax.mcaml`, or `assertions`, `top-level statements`, `same code` (`SAME`) | `tools/sim_check_everyday_syntax.py` |
| `GT:name` | `scripts/tests/test_generic_types.mcaml` | `tools/sim_check_generic_types.py` |
| `CD:name` | `scripts/tests/test_closures_in_data.mcaml` | `tools/sim_check_closures_in_data.py` |
| `STR:name` | function `name` in `scripts/tests/test_strings.mcaml` | `tools/sim_check_strings.py`; under 17 builds, `tools/test_strings.py` |
| `SP:name` | entry `name` of `PROGRAMS` in `tools/test_strings.py` | same |
| `MT:name` | `scripts/tests/test_mutual_tail.mcaml` | `tools/sim_check_mutual_tail.py` |
| `MR` | `scripts/tests/multirun_guard.mcaml` | `tools/sim_check_multirun.py` |
| `GR` | `scripts/demos/graph_*.mcaml` | `tools/sim_check_graph.py` |
| `U:file/"case"` | alcotest case `"case"` in `test/file.ml` | `dune test` |
| `CL` | `tools/test_sim_chain_limit.py` | run by `verify_canary.py` |
| `YU` | `scripts/tests/test_yield_unwind.mcaml` | `tools/test_yield_unwind.py` |
| `TK` | generated programs, demos | `tools/sim_check_ticks.py` |
| `DFE` | `tools/test_dfe.py` | run by `verify_canary.py` |

All checkers above run under `python3 tools/verify_canary.py` (and CI,
in several layouts); the alcotest suites run under `dune test`. Test
functions are cited by name rather than line number so that edits
above them do not break citations.

---

## 1. Programs and compilation units

1.1. A program is one text read from stdin (or the positional input
file): a sequence of top-level declarations — `type` declarations,
`let` globals and `let` functions — in any interleaving. There is no
module system. *Pinned by every suite.* A function may use itself only
after `let rec` (`C:let without rec`); `let rec f … and g …` defines
several (`OF:t_rec_and`). Unlike OCaml, a function may use later ones
either way (`OF:t_later_def`). The syntax MCaml had before
(`fun f(x: int) = …`, `val`, `ref int`, `(a, b) -> c`) is a compile error
that says what to write (`C:old fun definition`, `C:old val`, `C:old parameters`,
`C:old function type`, `C:old unit function type`, `C:old ref type`); `tools/to_ocaml_syntax.py`
converts old files. `let a = … and b = …` without `rec` defines several
globals or functions at once (`EV:top_and`; a repeated name:
`C:top-level let and, same name`). Since any function may use any other,
functions defined this way do see each other, unlike in OCaml.

`let f = fun x y -> e` and `let f = function p -> e | …` define a function
exactly as `let f x y = e` does (`EV:def_fun`, `EV:def_function`,
`EV:same code`), also after `rec` and `and` (`EV:def_rec`, `EV:def_and`) and
for local functions after `let rec` (`EV:def_local`). A type may be given,
`let f : int -> int = fun x -> …`; it can make several nested `fun`s one
function (`fun a -> fun b -> …` of type `int -> int -> int`), or say that
what `f` returns is a function (`EV:def_result`, `C:let f = fun, result type`,
`C:let f = fun, no function type`, `C:let f = fun, too many parameters`,
`C:let f = fun, parameter type`). `let rec` of anything else is an error
(`C:let rec of a value`, `C:local let rec of a value`), and so is a top-level
`let f = add 1`: write `let f x = add 1 x`.

1.2. **`include "path"`.** Before lexing, a line consisting of exactly
`include "path"` is replaced by that file's contents. Paths resolve
against the including file's directory (the cwd for stdin); each file
is spliced at most once per compile, so cycles terminate; a missing
file is a compile error. Semantics are exactly `cat`.
`U:test_source_include/"directive parsing"`, `"basic splice"`,
`"nested + includer-relative"`, `"once-per-file + cycle termination"`,
`"missing file fails loudly"`, `"no-directive passthrough"`.
Diagnostics inside included text name the included file and line:
`U:test_srcloc/"include line map"`.

1.3. **Declaration order.**
- A type declaration may only mention types declared before it
  (`P-rej:type_decl_no_forward_ref`), itself, or the other types of its
  `type … and …` group: `SX:t_mutual_types`, `SX:t_mutual_record`. An
  alias (§4.9) may name a type declared later: `SX:t_alias_adt`.
- A function may call a function defined later, a polymorphic one at
  several types too: `E:e37_forward_call_monotype`, `GT:t_forward`,
  `GT:t_forward_list`. How: §5.7.
- A function signature may name a type declared later in the file
  (all type declarations are registered before any function is
  typed). *Unpinned.*

1.4. **Errors.** Every compile error exits nonzero and writes no
`.mcfunction` file; type and parse errors are prefixed with
`file:line:col:`. `C:type error`, `C:parse error`, `C:unbound function`,
`C:string plus`, `C:reserved name`, `C:bad val RHS`;
`U:test_srcloc/"binop at operator"`, `"innermost location wins"`,
`"recovered error does not leak"`.

1.5. **Entry points and dead-function elimination.** With no entry
set every function is emitted. An entry set — `pub let` in the
top-level text (a `pub` inside an `include`d file is ignored, with a
note), `-e f,g` / `--entry f`, or `MCAML_ENTRIES=f,g`, all unioned —
keeps only the entries, what they reach (calls, tail calls, closures
they build, `function mcaml:` names in `cmd!`) and the globals those
functions use; every kept file is identical to the unpruned build's.
Naming an unknown function, or one that only exists as call-site
specializations (array/function parameters), is a compile error, as is
an entry option naming no function. A declared entry that only a
pruned function called is not a public entry (§19.5), so it gets no
heap reset. `DFE`, `U:test_cli/"malformed options fail"`,
`U:test_fmt/"pub let kept"`.

1.6. **Top-level statements.** `let () = e` and `let _ = e` at the top
level run `e` when the datapack loads, and again at every `/reload`:
right after the global arrays get their values, in source order, those of
`included` files included. `EV:top-level statements`. They are gathered
into one function, `__main`, which `__globals_init` calls (so `__main` is
a reserved name). It runs as the server: no player is `@s`, and at the
first start of a world no player may be online to see a `tellraw`. It may
pause like any run (§20.1), and until it ends the entry points answer
"busy". If a run is paused when the datapack is reloaded, the statements
are refused like any other call. With an entry set (§1.5), top-level
statements are always kept: `DFE`. `let () = e` needs a `unit` value
(`C:top-level let () of an int`). A top-level `let` cannot take a value
apart (`C:top-level pattern`): globals are arrays only (§13.4).

## 2. Lexical structure

Source: `src/lexer.mll`.

2.1. **Whitespace** is space, tab, `\r`, `\n`, `\r\n`. *Pinned by every
suite.*

2.2. **Comments** are `(* … *)` and nest. As in OCaml, a string literal
or a quoted character (`'"'`) inside a comment hides its contents, so a
`*)` in a string does not end the comment; a lone `"` in a comment is
an error. The head of `scripts/tests/test_everyday_syntax.mcaml`,
`U:test_fmt/"precedence traps"`, `C:comment left open`,
`C:string left open in a comment`.

2.3. **Integer literals** are `[0-9]+` — no sign. `-` is always an
operator: `x-1` is subtraction (`P:sp16_unary_minus`). Unary minus on a
literal folds into the literal (`-7` is the constant −7,
`S:t02_sub_negative_result`); on any other int expression it is
`0 - e`. The literal's value is not range-checked against 32 bits
(see [Discrepancies](#22-discrepancies), D1). *Range: unpinned.*

2.4. **Float literals** are `[0-9]+ '.' [0-9]*` (`1.` is legal, `.5` is
not). There is no float unary minus on non-literals except `~-. e`
(= `0.0 -. e`), `S:t46_fneg`, `OF:t_float_neg`.

2.5. **Identifiers** are `[A-Za-z_][A-Za-z0-9_]*`. A Capitalized
identifier is a constructor; anything else is a variable or function
name (`D:d01_nullary_enum`). Keywords cannot be identifiers, and the
type names are keywords: `let rec and in if then else fun function pub val mutable
cmd! ref for to downto while do done begin end int float bool unit sel
pos arr mat list array region type match with when as of land lor lxor
lsl lsr asr lnot mod assert true false`. `P-rej:keyword_not_identifier`
(`let pos = 1` is a parse error), `C:mod is a keyword`. `not` is a
predefined function, not a keyword: a program may define its own
(`EV:not_local`).

2.6. **Type variables** are `'` followed by `[A-Za-z0-9_]*` (`'a`).
`U:test_parser_g4b/"multi-param decl"`. In a type declaration they are
its parameters (§4.5), in an annotation unknown types (§5.8).

2.7. **String literals** are `"…"` with escapes `\" \\ \/ \b \f \n \r
\t \' \ ` (a space), `\ddd` (decimal) and `\xHH` (a code up to 255:
`C:char escape`), `\u{…}`, and `\` at the end of a line, which skips the
line break and the next line's indentation. They may span lines.
`STR:t_literals`, `P:sp24_cmd_verbatim`,
`U:test_srcloc/"multi-line string"`.

2.7a. **Char literals** are `'a'`, `'\n'`, `'\''`, `'\065'`, `'\x41'`: one
character with a code of at most 255 (`C:char literal`). `STR:t_chars`,
`STR:t_get`.

2.8. **Selector literals** `@a @e @p @r @s`, optionally followed by one
`[…]` with no `]` inside. **Position literals** `<x, y, z>` whose parts
are a number, `~`/`~n` (relative) or `^`/`^n` (local), each optionally
negative. Both are inert values (§18). `P:sp19_sel_pos_inert`. `@`
followed by anything else is the append operator (§13.5). `xs @tail`
appends (a selector never runs into a longer word), but `xs @a` is a
selector: write `xs @ a`. `SX:t_append`.

2.9. **Operators and punctuation**: `+ - * / % mod` (int), `+. -. *. /.`
(float), `~-.`, `= <> != < > <= >=`, `&& ||`, `!` (deref), `:=`, `::`,
`@` (list append), `^` (string join), `.[ ]` (character of a string), `<-` (array and field store), `land lor lxor lsl lsr asr lnot`
(bitwise, §7.5),
`|>`, `@@`, `->`, `|`, `;`, `,`, `:`, `.`, `( ) [ ] { } [| |]`. Equality
is `=`, there is no `==`. `<>` and `!=` mean the same (`EV:neq`,
`EV:neq_old`), and so do `mod` and `%` (`EV:mod_pct`, `EV:same code`).

## 3. Grammar

Derived from `src/parser.mly` (menhir, zero conflicts). Notation:
`x*` zero or more, `x?` optional, `{x ","}` comma-separated.

```
program    ::= decl* EOF
decl       ::= "let" binding ("and" binding)*
             | "pub"? "let" fundef
             | "pub"? "let" "rec" fundef ("and" fundef)*
fundef     ::= ID params (":" typ)? rhs
             | ID (":" typ)? "=" (a `fun` or `function`)
binding    ::= fundef | (ID | tpattern) (":" typ)? rhs
             (at the top level: an ID, `()` or `_`)
rhs        ::= "=" seq_expr | "=" expr "," {expr ","}     (tuple)
params     ::= param param*
param      ::= ID | "(" ")" | "(" tpattern (":" typ)? ")" | precord
             | "type" tbind ("and" tbind)*
tbind      ::= tparams? ID "=" "|"? ctor ("|" ctor)*
             | tparams? ID "=" typ                      (alias)
             | tparams? ID "=" "{" field_decl (";" field_decl)* ";"? "}"
tparams    ::= TYVAR | "(" {TYVAR ","} ")"
ctor       ::= CTOR | CTOR "of" typ_atom ("*" typ_atom)*
field_decl ::= "mutable"? ID ":" typ

typ        ::= typ_atom ("*" typ_atom)*                 (tuple if 2+)
             | typ_atom ("*" typ_atom)* "->" typ        (one argument each)
typ_atom   ::= "int" | "float" | "bool" | "unit" | "sel" | "pos"
             | "arr" "[" ("int"|"float") "," INT "]"
             | "mat" "[" ("int"|"float") "," INT "," INT "]"
             | "list"
             | ID | TYVAR | "(" typ ")"
             | typ_atom ID | typ_atom ("list" | "array" | "ref")   (postfix application)
             | "(" typ "," {typ ","} ")" ID

seq_expr   ::= expr ";"? | expr ";" seq_expr
expr       ::= simple | simple simple simple*             (call, `f x y`)
             | SELECTOR
             | "<" coord "," coord "," coord ">"
             | "cmd!" STRING
             | expr binop expr | expr bitop expr | "lnot" simple
             | expr ("@" | "^") expr | expr "::" expr | "-" expr
             | "let" binding ("and" binding)* "in" seq_expr
             | "let" "rec" fundef ("and" fundef)* "in" seq_expr
             | "if" expr "then" expr ("else" expr)?
             | expr "|>" expr | expr "@@" expr
             | "ref" simple | "assert" simple | expr ":=" expr
             | "for" ID "=" expr ("to" | "downto") expr "do" seq_expr "done"
             | "while" seq_expr "do" seq_expr "done"
             | expr "<-" expr                          (array element or field)
             | "region" "(" "fun" "(" ")" "->" seq_expr ")"
             | "fun" params "->" expr
             | "match" (seq_expr | expr "," {expr ","}) "with" "|"? arm ("|" arm)*
             | "function" "|"? arm ("|" arm)*
simple     ::= INT | FLOAT | "true" | "false" | STRING | CHAR | ID
             | "(" operator ")"                           (§14.7)
             | "(" ")" | "(" seq_expr (":" typ)? ")" | "begin" seq_expr? "end"
             | "(" expr "," {expr ","} (":" typ)? ")"     (tuple)
             | "{" (simple "with")? field (";" field)* ";"? "}"
             | "[" "]" | "[" {expr ";"} ";"? "]" | "[|" ({expr ";"} ";"?)? "|]"
             | "!" simple | "~-." simple | simple "." ID
             | simple "." "(" seq_expr ")"             (array element)
             | simple "." "[" seq_expr "]"             (character of a string)
field      ::= ID ("=" expr)?
arm        ::= tpattern ("when" expr)? "->" expr
tpattern   ::= pattern | pattern "," {pattern ","} ("as" ID)?
pattern    ::= cpat ("|" cpat)* | pattern "as" ID
cpat       ::= bpat ("::" cpat)?
bpat       ::= apat | CTOR apat
apat       ::= INT | "-" INT | STRING | CHAR | ID | "[" "]"
             | "[" pattern (";" pattern)* ";"? "]"
             | "(" tpattern (":" typ)? ")" | precord
precord    ::= "{" pfield (";" pfield)* (";" "_")? ";"? "}"
pfield     ::= ID ("=" pattern)?
```

A tuple needs no parentheses after the `=` of a `let`, after `match`, and
in the pattern of a `let` or an arm (`EV:let_tuple`, `EV:match_tuple`).
Elsewhere it does; OCaml asks for them nowhere.

3.1. **Precedence**, loosest to tightest: `;` < `if` bodies < `:= <-` (right) < `||` < `&&` <
`= <> != < > <= >= |>` (left) < `@ @@ ^` (right) < `::` (right) < `+ - +. -.`
(left) < `* / % mod *. /. land lor lxor` (left) < `lsl lsr asr` (right) <
prefix `-` < calls `f x`, `ref x`, `lnot x`, `assert x` < postfix `.( )` and `.` <
prefix `!` and `~-.`. These are OCaml's levels, so `!r.x` is `(!r).x`
(`OF:t_deref_field`), `- f x` negates the call (`OF:t_neg_call`),
`ref f x` is an error (`C:ref takes one operand`), and `r := x |> f`
assigns the piped result (`OF:t_pipe_prec`, `OF:t_pipe_if`).
`1 + x mod 4 * 3`: `EV:mod_prec`. `not a && b` is `(not a) && b`
(`EV:not_and`).
`2 + 3 * 4 = 14`: `S:t01_arith_precedence`. Comparisons are left
associative, so `a < b < c` compares a bool and is a type error
(§5.4). The bitwise levels: `SX:t_bit_prec`; that the formatter's
output re-parses to the same tree checks every level:
`U:test_fmt/"random AST round trip"`.

3.2. **`if c then a`** means `if c then a else ()`, so `a` must be
`unit`: `P-rej:if_without_else_is_unit`. An `else` belongs to the
nearest `if`. Branches are `expr`, not `seq_expr`: write
`if c then (a; b) else c`, or `begin a; b end` — `begin`/`end` are
parentheses. A `;` after an `if` sequences after the whole `if`.
`SX:t_if`, `SX:t_begin`.

3.3. **Calls** are written `f x y` (`OF:t_call`), and bind tighter than
any binary operator (`OF:t_binds_tightest`), so a negative or compound
argument needs parentheses: `f (-1) (a + b)`; `f x - 1` subtracts
(`OF:t_minus`, `OF:t_negative`). What is called may be any `simple`:
`(!r) 1`, `o.step 4`, `(f 1) 2` (`OF:t_deref`, `OF:t_field`,
`OF:t_paren_head`). `f ()` calls a function without parameters.

`(x, y)` is always one tuple, with or without a space before it: `f (x, y)`
and `f(x, y)` pass one argument (`OF:t_tuple_arg`, `OF:t_glued`). Giving
it to a function of two is an error that says so:
`C:tuple for two arguments`, `C:tuple, unannotated`.

`[` always starts a list, with or without a space: `f [1; 2]` and `f[1; 2]`
pass one (`OF:t_list_arg`); an element is `xs.(0)`, also as an argument:
`f xs.(0)` (`OF:t_index`).

`x |> f a b` is `f a b x`: `S:t60_pipe`, `OF:t_pipe_last`,
`OF:t_pipe_paren_last`, `OF:t_tuple_pipe`. `f a @@ x` is `f a x` too, and
groups to the right: `f @@ g @@ x + 1` is `f (g (x + 1))` (`EV:at`,
`EV:at_right`, `EV:at_partial`, `C:@@ without a function`). Either side
may be a lambda (`EV:at_fun`, `EV:pipe_fun`). Both cost nothing over the
direct call (`EV:same code`).

3.4. **Match arms and lambda bodies extend as far as possible**: a
nested `match` takes every following `| arm`, so parenthesize an inner
match (as in `D:d23_tuple_in_ctor`). They also take every following `; e`,
as a `let` body does: `| n -> f n; n + 1` runs both in that arm, and
`fun () -> r := 1; !r` returns `!r` (`EV:semi_arm`, `EV:semi_when`,
`EV:semi_fun`, `EV:semi_function`). An `if` branch does not
(`EV:semi_if`). So lambdas in a list or array need parentheses:
`[(fun x -> x); (fun x -> x + 1)]`; without them it is one lambda, as in
OCaml.

`fun`, `function`, `match`, `let` and `if` need no parentheses as the
right operand of any operator: `x |> fun v -> …`, `1 + match x with …`,
`a :: if c then l else []`. They extend as far as possible, taking the
operators after them. `EV:right_fun`, `EV:right_function`, `EV:right_if`,
`EV:right_match`, `EV:right_let`, `EV:right_minus`. As in OCaml they do
as an argument: `f (fun x -> …)` (`C:fun as an argument`).

3.5. **`let` with a pattern** takes any pattern (§12.2) that always
matches: tuples, records, constructors of one-constructor types, `_`,
`as`, at any depth. `D:d21_destructuring_let`, `D:d20_tuple_swap`,
`EV:let_nested`, `EV:let_ctor`, `EV:let_record`, `EV:let_as`. One that can
fail is an error (`C:refutable let`), where OCaml only warns.
`let () = e in b` is `e; b` with `e` of type `unit` (`EV:let_unit`,
`C:let () of an int`); `let _ = e in b` drops any value.

3.5a. **`let x = a and y = b in …`** evaluates `a`, then `b`; neither sees
`x` or `y` (`EV:let_and`, `C:let and, not recursive`). Functions and
patterns can be mixed in (`EV:let_and_fun`), a name can be bound once
(`C:let and, same name`).

3.5b. **Type annotations**: `(e : t)`, `let x : t = e`, `(p : t)` in a
pattern. The value must have type `t` (`EV:annot`, `EV:let_annot`,
`EV:annot_match`, `C:annotation`, `C:let annotation`, `C:pattern annotation`,
`C:top-level annotation`), which costs nothing (`EV:same code`). A type
variable there is one unknown type for the whole definition (§5.8,
`C:annotations sharing a type variable`).

3.6. **Lists**: `[a; b; c]` is `a :: b :: c :: []`. `S:t36_cons_head`,
`D:d15_cons_binders`. A `;` may follow the last element of a list, array,
record or sequence: `EV:trailing`.

## 4. Types

4.1. **Base types**: `int`, `bool`, `unit`, `float` (§16), `string` and
`char` (§16a), `sel`, `pos`. `string` and `char` are not keywords: a
program that declares a type of that name gets its own.

4.2. **Sized arrays and matrices**: `arr[int, N]`, `arr[float, N]`,
`mat[int, M, N]`, `mat[float, M, N]`, for parameters only: a request for a
copy of the function for each array it is given. §10.4.

4.3. **Arrays**: `t array`, as in OCaml: a mutable array of any element
type but `unit`, its length set at run time. §10.6.

4.4. **Lists**: `t list`, polymorphic (`'a list`); the bare keyword
`list` means `int list`. `E:e19_len_three_elem_types`,
`E:e26_list_of_lists`, `S:t36_cons_head`.

4.5. **Tuples** `t1 * t2 * …`; **records** declared with
`type r = { f : t; … }`; **algebraic data types** declared with
`type t = A | B of t1 * t2`. A constructor's fields are split on the
top-level `*`, so a tuple-typed field needs parentheses:
`of (int * int)`. `D:d23_tuple_in_ctor`. ADTs may take type parameters
(`type 'a box = …`, `type ('a, 'b) either = …`), applied postfix
(`int box`, `(int, bool) either`): `U:test_parser_g4b/*`. So may records
(`type ('a, 'b) pair = { fst : 'a; snd : 'b }`): `GT:t_construct`,
`GT:t_pattern_param`, `GT:t_nested_pattern`, `GT:t_function_field`, and
types declared together (`GT:t_tree`, `GT:t_tree_map`). The parameters
used must be the ones declared, each once, and a use gives all of them:
`C:undeclared type variable in a generic record`,
`C:duplicate record parameter`, `C:generic record without its argument`,
`C:generic record with too many arguments`. All fields of one value agree
on them: `C:generic record fields that disagree`.

4.6. **Function types**: `t -> r` (one argument; `t1 * t2 -> r` is one
tuple argument), `unit -> r` (none, `OF:t_unit_type`), `t1 -> t2 -> r`
(two). `U:test_parser_g4b/"arrow annotation"`, `ST:S3`.

4.7. **Refs**: `t ref` for any type `t`, inferred like any other type
(`MU:t_param`, `MU:t_nested`, `MU:t_ref_of_fun`). `E-rej:value_restriction`
(a `ref []`), `CF:ref_call`.

4.8. **Namespaces.** Constructors share one global namespace, as do
record field names: two types may not declare the same constructor or
field. `P-rej:ctor_global_namespace`,
`P-rej:record_field_global_namespace`.

4.9. **Aliases** `type t = int`, `type 'a pair = 'a * 'a` stand for
their right side everywhere, before type checking; messages show the
expanded type. `SX:t_alias`, `SX:t_alias_arr`, `GT:t_alias`,
`GT:t_alias_record`; an alias may not lead
back to itself (`C:cyclic alias`) or name an unknown type
(`C:alias of nothing`).

4.10. **`option`** (`None | Some of 'a`) is predefined. A program that
declares its own `option`, `None` or `Some` gets only its own.
`SX:t_option`.

## 5. Type inference

5.1. **Hindley–Milner with let-polymorphism.** Parameter and return
annotations are optional and, when present, checked. `E:e01_infer_arith`,
`E:e03_checked_ret_annotation`, `E-rej:return_annotation_mismatch`,
`E-rej:arg_annotation_mismatch`, `E-rej:occurs_check_actionable`.
Top-level functions generalize (`E:e08_id_int` … `E:e15_id_nullary_ctor`);
`let`-bound syntactic values generalize (`E:e20_let_generalization`);
expansive right-hand sides (`ref e` above all) do not — the value
restriction: `E-rej:value_restriction`, `C:value restriction on a ref`,
`C:value restriction on a function made by a call`. A lambda is such a
value (`GT:t_let_lambda`). Local functions generalize as well
(`GT:t_capture`, `GT:t_local_group`), except over the types of enclosing
variables: `C:captured parameter stays monomorphic`,
`C:value restriction on a ref in a closure`,
`C:value restriction on a ref in a local function`. Pattern and lambda
binders are monomorphic, and so is a function inside its own definition:
`C:recursion inside a lambda is monomorphic`.

5.2. **Polymorphic functions compile once** — one uniform body, no
per-type clones (every value is one int, §19.2). `NO_CLONES` in
`tools/sim_check_phase_e.py`.

5.3. **Residual type variables default to `int`** at code generation.
`E:e07_residual_default`.

5.4. **Operators are monomorphic per family.** `+ - * / %` are
int-only and `+. -. *. /.` float-only; mixing is an error, not a
coercion: `E-rej:float_star_rejected`, `E-rej:int_star_dot_rejected`.
Comparisons `= != < > <= >=` and `compare` accept two operands of one
type: `int`, `float`, `bool`, `char` or `string` (`STR:t_compare_others`,
`STR:t_equal`, `STR:t_compare`, `P-rej:compare_bool_with_int`,
`C:compare two types`) — **not** ADTs, lists, tuples or records (there is
no structural equality): `P-rej:eq_on_adt_rejected`,
`E-rej:list_comparison_rejected`, `C:compare lists`. Operands whose type
is not known where the function is typed are `int` (§5.7): a function
that compares its own parameters works for one type, and one used with
strings needs `(x : string)`: `C:comparison of unknown type`. `&&`/`||`
take `bool`. `if` conditions must be `bool`: `P-rej:if_cond_must_be_bool`.

5.5. **Types that are not inferred**: `arr[..]` and `mat[..]` are only
ever written down; everything else, refs and arrays included, is inferred
(`AR:t_inferred`, `AR:t_poly`, `MU:t_param`, `MU:t_lit_arg`). Next to them
the other parameters still are:
`E:e35_array_forlift_shared_tvar`, `E:e36_template_with_inferred_param`.

5.6. **Calling a local.** Any local of function type can be called,
wherever its value came from: a parameter (annotated or not), a pattern
variable, a field, the result of another call. A local of a type not
yet known becomes a function by being called: `CD:t_tuple`,
`CD:t_list`. A local of any other type is an error:
`C:field is not a function`.

5.7. **Order of typing.** Functions are typed in source order first, a
call of a later function constraining that function's one type. If that
finds an error, the program is typed again from the start with every
function after the ones it uses; functions that use each other form a
group, generalized together (`GT:t_group`, `GT:t_forward`). Either
attempt may accept the program. The first one matters because operators
whose operand types are still unknown mean `int` (§5.4): `let f x y =
x < y` takes floats when a call with floats comes before it. If both
fail, the errors of the one with fewer are reported (the first, if
equal).

5.8. **Type variables in annotations** (parameters, results, lambdas,
local functions) stand for one unknown type each in the whole top-level
definition. They ask for no polymorphism: the body may decide what they
are. `GT:t_id`, `GT:t_map`, `GT:t_lambda`, `GT:t_local`,
`GT:t_instantiated`, `C:type variable solved by the body`,
`C:one type variable, two types`,
`C:type variable shared with a local function`. Messages use the name
written: `C:type variable shown by its name`. Unlike in OCaml, a local
function that generalizes over a variable no enclosing variable mentions
may be used at several types before the definition ends. There is no
`'a. 'a -> 'a`: a function cannot use itself at two types.

5.9. **`unit` as a type argument.** `unit option`, `unit list`, `id ()`:
`GT:t_unit_id`, `GT:t_unit_option`, `GT:t_unit_list`, `GT:t_unit_record`,
`GT:t_unit_event`, `GT:t_unit_map`. `unit -> t` and `'a -> t` with `'a` =
`unit` are the same type, though a function of the first takes nothing
at run time: `GT:t_unit_function`, `GT:t_unit_function_2`. The slot of a
unit value may hold any number; nothing can read it.

5.7. **Unbound names.** Once all signatures are known, a call to a
name that is neither a local, a constructor, a builtin at its arity
nor a declared function is an error: `C:unbound function`. A builtin at
the wrong arity reports the expected arity. *Arity message unpinned.*

## 6. Evaluation

MCaml is strict and call-by-value. Values are immutable except the
contents of refs and arrays and the `mutable` fields of records.

6.1. **Order.** Binary operands evaluate left to right
(`P:sp01_eval_order_binop`); call arguments left to right
(`P:sp02_eval_order_args`); tuple elements left to right
(`D:d27_tuple_eval_order`); record fields in **source** order, not
declaration order (`D:d38_record_eval_order`).

6.2. **Sequencing** `e1; e2` evaluates `e1`, discards it, and yields
`e2`: `S:t14_seq_value`.

6.3. **`let`** evaluates its right-hand side once and binds it;
shadowing is allowed: `S:t13_let_shadow`, `E:e05_let_chain_shadowing`.

6.4. **`if`** evaluates the condition, then exactly one branch; only
the taken branch's side effects happen: `S:t12_nested_if`,
`P:sp24_cmd_verbatim`.

6.5. **Calls.** Arguments are evaluated, then the callee runs; the
caller's live locals survive the call (§19.4): `S:t15_call_chain`,
`S:t16_fib_nontail`, `ST:S7` (3000-deep non-tail recursion). Mutual
recursion works (non-tail): `ST2:U3`. Heap values and arrays are
passed by handle, so the callee's writes are visible to the caller:
`S:t35_array_cross_func`, `ST:S4` (static array written through a
parameter).

6.6. **Tail calls.** A self-recursive call in tail position becomes a
loop (`return run function mcaml:<self>` after rewriting `param_N`):
`S:t17_tco_sum`, `S:t39_list_sum_tco`, `D:d18_list_sum_tco`,
`U:test_codegen_cfg/"self-TTail emits return run"`. The exit branch
runs exactly once (no re-execution in stacked frames):
`S:async_sum` via the `$async_exit_runs` assertion in
`tools/sim_check_suite.py`. Tail calls to *other* functions (including
mutual recursion) are ordinary calls and use stack depth. *Unpinned
(PRODUCTION_PLAN 3a).*

6.7. **No exceptions, no runtime errors.** No MCaml operation traps:
division by zero has a defined result (§7.3), and out-of-range array
indices read 0 / write nothing (§10.5). Only `assert` and a string
operation with a bad position (§16a.5) stop a program.

6.8. **`assert e`** does nothing if `e` is true. If it is false, the
position is shown in the chat of every player,
`[MCaml] Assertion failed: file:line`, and the whole run stops: nothing
that would come after it runs, in any caller, and nothing can catch it.
`$ret` is then unset (it has no value at all), and `$busy` stays 1 until
the next tick, when the call frames, paused work and heap cells of the
run are dropped; the next call starts clean. What the run changed before
(arrays, refs, the world) stays. `EV:assertions`. `assert e` is `unit`
(`C:assert is unit`), but `assert false` has any type and serves as the
"cannot happen" arm of a `match`. A true assertion costs its condition
and one or two commands; to have none in a release, take them out: there
is no flag that ignores them.

## 7. Integers

7.1. `int` is a signed 32-bit scoreboard value. Literals may be written
up to the lexer's range; see D1. *Pinned via §7.2.*

7.2. **Wrap-around.** `+ - *` wrap two's-complement, both at runtime and
when the compiler folds constants: `P:sp09_wrap_runtime`,
`P:sp10_wrap_folded`, `U:test_const_fold/"int32 wrap literals"`,
`"int32 wrap rewrites"`. `S:t09_mul_large` (no overflow).

7.3. **Division and modulo are floor** (`Math.floorDiv` /
`Math.floorMod`, the result of `%` takes the divisor's sign), matching
vanilla `/=` and `%=` (measured in-game 2026-07-07):
`-7 / 2 = -4`, `-7 % 3 = 2`. Runtime: `S:t05_div_neg_runtime`,
`S:t08_mod_neg_runtime`; folded: `S:t04_div_neg_folded`,
`S:t07_mod_neg_folded`; positives `S:t03_div_trunc_pos`,
`S:t06_mod_pos`; `U:test_const_fold/"floor literals"`,
`"floor grid identity"`, `"Div/Mod const rewrite"`.
`MIN_INT / -1 = MIN_INT`: `P:sp11_min_div_neg1_runtime`.

`mod` is another spelling of `%` (`EV:mod`), so it differs from OCaml's
on negative numbers: `-7 mod 3` is 2, not -1.

7.4. **Division or modulo by zero yields the dividend**: `a / 0 = a`
and `a % 0 = a`. Vanilla's `/=`/`%=` throw `arguments.operation.div0`
before writing, leaving the target (which already holds `a`)
unchanged; the constant folder declines to fold a zero divisor, so the
same rule holds with constant operands. `P:sp05_div_zero_runtime`,
`P:sp06_mod_zero_runtime`, `P:sp07_div_zero_const`,
`P:sp08_mod_zero_const`; the sim side is `verify/tests/sim_regress`
(see `verify/README.md`).

7.5. **Bitwise operators** `land lor lxor lnot lsl lsr asr` work on the
32-bit two's-complement value. A shift by 0 or less gives the left
operand; `lsl` and `lsr` by 32 or more give 0, `asr` by 32 or more
gives 0 or -1. Checked against Python over edge values and random
operands by `tools/sim_check_syntax.py`. Minecraft has no bitwise
commands: `lnot`, shifts by a constant and `land` with a constant
2^k - 1 are one or a few arithmetic commands; anything else is a loop
over the bits (up to 32 iterations).

## 8. Booleans

8.1. `bool` is the integer 0 or 1; a function returning `bool` leaves 0
or 1 in `$ret`: `P:sp21_bool_true`. `if` tests `matches 1`.
`S:t10_cmp_all_ops`, `S:t11_and_or`, `D:d10_bool_field`.

8.2. **`a && b` and `a || b`** evaluate b only if a leaves the result open, as
in OCaml: `P:sp03_and_lazy`, `P:sp04_or_lazy`, `STR:t_lazy`,
`STR:t_lazy_stores`, `STR:t_lazy_conditions`, `SP:short circuit`. So
`i < String.length s && s.[i] = c` is safe. If b is a call in tail position,
it is a tail call (§6.6): `STR:t_lazy_recursion`,
`U:test_short_circuit/"tail calls"`. As in OCaml, `( && ) a b` is the same
thing, but where `( && )` is a function value, given one argument, or fed by
`|>` or `@@`, both sides are values already: `STR:t_lazy_values`. A b that
can do nothing but read variables, refs, fields, arrays and strings,
calculate and compare, also through a small function, may still be computed
always, because nothing can tell and it is cheaper:
`U:test_short_circuit/"both sides"`. No optimization setting changes the
choice.

8.3. There are no boolean patterns (`match b with true -> …` is a
parse error); use `if`. `P-rej:bool_literal_pattern`.

8.4. **`not b`** negates. It is a function (`EV:not_value` passes it as
one), but calling it costs no more than writing the opposite test: `if not
c` swaps the branches, `not (a < b)` is `a >= b`, `not (not b)` is `b`, and
any other `not` is one subtraction. `EV:not`, `EV:not_cmp`,
`EV:not_not`, `EV:not_if`, `EV:same code`, `C:not of an int`.

## 9. Refs

9.1. `ref e` creates a cell, `!r` reads, `r := v` writes (unit).
`S:t20_ref_rmw`, `S:t19_for_sum`. `incr r` and `decr r` are predefined
for `int ref`, as calls or values; a program may define its own:
`MU:t_incr`, `MU:t_incr_value`, `C:incr of a bool ref`.

9.2. **A ref is a value, and every evaluation of `ref e` makes a new
one**, as in OCaml. It can be named again, passed, returned, stored in
data, arrays and other refs, and captured; all names of one ref see its
writes. `MU:t_alias`, `MU:t_param`, `MU:t_swap_self`, `MU:t_result`,
`MU:t_list`, `MU:t_incr_element`, `MU:t_nested`, `MU:t_repoint`,
`MU:t_choose`, `MU:t_loop_refs`. So each level of a recursion and each
closure a factory makes has its own: `P:sp25_ref_per_recursion_level`,
`P:sp26_ref_per_factory_call`, `MU:t_mutual`, `MU:t_factory`,
`MU:t_reenter_closure`. A new ref of a new empty list has one element
type (§5.1): `C:value restriction on a ref`,
`C:value restriction on a ref returned by a function`,
`C:value restriction on a ref in a tuple`.

9.3. Refs are visible to `for` bodies, local functions and lambdas by
reference: `S:t19_for_sum`, `NR:nested_sum`, `NR:deep_sum`,
`RG:lambda_ref_loop`, `RG:lambda_ref_shared`, `MU:t_down`.

9.4. **Where it lives.** The compiler keeps a ref in one fixed score,
`$ref_<name>_<N>` (§19.1), when the program cannot tell the difference:
the ref is bound by `let x = ref e`, used only by `!x`, `x := e` and
functions that do not outlive the call, and its function is not entered
again while the ref is still needed. Any other ref is a heap cell, which
costs about four to six times as many commands to use; the build says
which and why (`[ref] x (file:line:col): on the heap: …`). The choice never
changes a result: `U:test_storage/*`, and every `MU:` entry and fuzzed
program also runs with `MCAML_NO_FIXED_REFS=1`, which puts everything on
the heap.

9.5. **After the run.** Refs of both kinds survive pauses (`MU:t_pause`).
A fixed one also keeps its value after the run, in `$ref_<name>_<N>`
(`P-abi:` ref slot check); a heap one is gone, like the rest of the heap
(§19.5). To read a result from chat after a run, use the return value or
a ref that is only read and assigned in the function that binds it.

## 10. Arrays and matrices

10.1. **An array is a value**, `t array`, as in OCaml. A literal
`[| a; b |]`, `Array.make`, `Array.init` and `Array.copy` each make a new
one every time they are evaluated. It can be named again, passed,
returned, stored and captured, and all its names see its writes:
`AR:t_alias`, `AR:t_return`, `AR:t_record`, `AR:t_ctor`, `AR:t_ref`,
`AR:t_closure`, `AR:t_recursion`; for literals `MU:t_lit_arg`,
`MU:t_lit_result`, `MU:t_lit_alias`, `MU:t_lit_closure`,
`MU:t_lit_recursion`, `MU:t_lit_tree`. `[||]` is the empty array:
`MU:t_empty`.

10.2. Reads `a.(i)` and writes `a.(i) <- v` take any int index. The older
`a[i]` is an error that names the new form: `C:bracket index`,
`C:element assigned with :=`. `S:t23_arr_static_get` … `S:t31_mat_dyn`
(constant and computed indices, read-modify-write, computed literal
elements `S:t28_arr_lit_dyn`, floats `S:t29_float_arr`).
`a.(i) <- v` evaluates `a`, `i`, then `v`: `AR:t_order`.
In an array of refs, `a.(i) := v` writes the ref: `MU:t_ref_elements`.

10.3. **Matrices** are arrays of arrays: `m.(i).(j)`, and `m.(i)` is the
row itself. `S:t30_mat_static`, `S:t31_mat_dyn`, `MU:t_row`, `MU:t_grid`.
Rows may differ in length (`MU:t_jagged`) and hold floats
(`MU:t_float_matrix`). All elements have one type:
`P-rej:array_elements_uniform`.

10.4. **Array parameters.** A parameter `(a : int array)`, or one without
a type, takes any array. A parameter annotated `arr[t, N]` or
`mat[t, M, N]` takes an array of that size whose length the compiler
knows, and asks for a copy of the function made for that array, which
reads and writes it directly: `S:t32_dotp_mono_a`, `S:t33_dotp_mono_b`,
`E:e36_template_with_inferred_param`, `MU:t_specialized`,
`C:array literal of another length`. If an array it is given has to be on
the heap (§10.7), the parameter is an ordinary one. A result cannot have
such a type: `P-rej:static_array_result`.

10.5. **Out-of-range indices are not checked** at compile time or
runtime; vanilla's NBT-path rules decide (measured on a 26.3 server,
2026-12-08 and, for `t array`, 2026-12-29). A read past either end yields 0 (the `data get` fails and
its `execute store` writes 0). A negative index `-k` with `k <= n`
counts from the end like an NBT path (`a.(-1)` is the last element). A
write past either end changes nothing. An array on the heap behaves the
same and never touches another array: `AR:t_oob2`. (OCaml raises
`Invalid_argument`.) Pinned by
`verify/tests/oob_arrays.mcaml` (`oob_all`, run by
`tools/test_sim_semantics.py`) and the `t_s_*` cases in
`verify/tests/sim_semantics/`; whether the compiler should reject
constant out-of-range indices is open (D11).

10.6. **Functions**, OCaml's: `Array.make n x`, `Array.length a`,
`Array.get a i`, `Array.set a i v`, `Array.init n f`, `Array.copy a`,
`Array.fill a first len x`, `Array.iter f a`: `MU:t_library`,
`MU:t_library_empty`.
- The element type is any type of value, arrays, functions and `unit`
  included: `AR:t_nested`, `GT:t_array_unit`, `MU:t_fun_elements`. Generic
  types and annotations take arrays like any other type:
  `GT:t_array_generic`, `GT:t_array_annot`, `GT:t_array_poly_local`,
  `AR:t_poly`. An array expression other than `[||]` is not a syntactic
  value, so `Array.make 1 []` has one element type (§5.1):
  `C:value restriction on an array in a lambda`,
  `C:value restriction on an array in a local function`,
  `C:value restriction on an array filled in a loop`,
  `C:value restriction on an array in a generic record`,
  `C:value restriction on an array and an annotation`,
  `C:value restriction on an array literal`. `Array.make` puts the same `x` in every slot,
  so `Array.make 2 (Array.make 3 0)` has one shared row, as in OCaml:
  `AR:t_shared_rows`.
- `n` may be computed (`AR:t_make_13`); `n <= 0` gives an empty array
  (`AR:t_make_neg`; OCaml raises for a negative length).
- `Array.make`, `length`, `get` and `set` are built in: they need all their
  arguments (`C:array arity`, `C:array function as a value`); wrap one in a
  `fun` to pass it on. `a |> Array.length` and `Array.make n @@ x` give them
  all (`GT:t_array_apply`). The others are ordinary functions.

10.7. **Where it lives.** As for refs (§9.4): a literal bound by `let` and
only indexed, measured or given to an `arr[..]` parameter has fixed
storage chosen at compile time, which is faster; any other array is a heap
cell, freed at the end of the run. The build says which literals went to
the heap and why (`[array] a …`). `U:test_storage/"alias"`,
`"array for a specialized parameter"`, `"matrix row"`,
`"constant array nobody writes"`.

## 11. `for` loops

11.1. `for i = lo to hi do body done` runs `body` for `i = lo, lo+1,
…, hi-1`: the upper bound is **exclusive**. `S:t19_for_sum`,
`S:t22_for_zero_iters`. If `lo >= hi` the body never runs:
`P:sp13_for_lo_above_hi`.

11.2. `lo` and `hi` are evaluated once, before the first iteration:
`P:sp12_for_hi_once`. Both must be `int`:
`P-rej:for_bound_must_be_int`.

11.3. The loop is an expression of type `unit`; `i` is an immutable
`int` in scope only in `body`; loops nest: `S:t21_nested_for`,
`NR:nested_sum`. `body` is typed like any expression, its value dropped:
`C:loop bodies are typed`, `C:undefined variable in a loop`,
`C:loops constrain the parameters they capture`, `GT:t_loop_hof`,
`GT:t_loop_capture`.

11.4. `for i = hi downto lo do body done` runs `i = hi, hi-1, …, lo`:
**both** bounds are included, as in OCaml, unlike `to`. So
`for i = n - 1 downto 0` visits what `for i = 0 to n` visits, backwards.
Nothing runs if `hi < lo`. `hi` is evaluated first, each once.
`SX:t_downto`, `SX:t_downto_dyn`.

11.5. `while c do body done` tests `c` before every round.
`SX:t_while`, `SX:t_while_nested`.

## 12. ADTs and pattern matching

12.1. A constructor takes one argument, `C a`. If it was declared with
several fields (`C of int * int`), that is one value for each in
parentheses, `C (a, b)`; if with one, `(a, b)` is a tuple, as in
`Some (1, 2)` (`OF:t_some_pair`, `C:curried constructor`). In a pattern
`C _` ignores all fields (`OF:t_ctor_wild`). A nullary constructor is
written bare. `D:d01_nullary_enum`,
`D:d02_ctor_field_dispatch`, `D:d03_single_ctor`. Constructor fields
may be any value type, including lists, tuples, records, other ADTs,
floats and bools: `D:d10_bool_field` … `D:d13_adt_in_adt`,
`D:d23_tuple_in_ctor`, `D:d33_record_in_ctor`. Functions may be
stored in them too (§14.6).

12.2. Patterns: constructor (nested), int literal (including negative),
string and char literals (`STR:t_patterns`, `C:string pattern on a char`),
variable, wildcard `_`, `[]`, `h :: t`, `[p; q]` (a list of exactly two,
the same as `p :: q :: []`: `EV:list_pat`, `EV:list_pat_values`,
`EV:list_pat_nested`, `EV:same code`, `C:list pattern, not exhaustive`,
`C:list pattern, unreachable`, `C:list pattern, element type`), tuple, record (fields in any
order, omitted fields are wildcards). `D:d04_nested_patterns`,
`D:d06_int_literal_arms`, `P:sp23_neg_int_pattern`,
`D:d07_wildcard_fields`, `D:d14_list_dispatch` … `D:d17_int_literal_heads`,
`D:d24_ctor_in_tuple`, `D:d30_record_pattern`,
`D:d31_record_omit_fields`. In a record pattern `x` alone means `x = x`
(`EV:pun_match`, `EV:pun_param`), and a last `_` says that fields are
left out on purpose; it changes nothing, since omitted fields are always
allowed (`C:_ first in a record pattern`).

12.3. The scrutinee is evaluated once; arms are tried top to bottom and
the first match wins: `D:d04_nested_patterns`,
`D:d17_int_literal_heads`.

12.4. **Exhaustiveness and redundancy are errors**, not warnings, with
an example of an unmatched value: `P-rej:adt_match_inexhaustive`,
`P-rej:adt_match_redundant`, `E-rej:inexhaustive_inferred_scrutinee`,
`E-rej:inexhaustive_witness_cons`, `E-rej:redundant_arm_inferred`. A
match on `int` therefore needs a variable or `_` arm
(`D:d06_int_literal_arms`), and so does one on `string` or `char`
(`C:string patterns not exhaustive`, `C:char patterns not exhaustive`,
`C:string pattern twice`). Destructuring `let` uses the same check.

12.5. **Guards.** `p when g -> e` is taken when `p` matches and `g`,
which sees `p`'s variables, is true; otherwise matching goes on with
the arms below. `g` runs only if `p` matched. A guarded arm does not
count towards exhaustiveness. `SX:t_guard`, `SX:t_guard_fall`,
`SX:t_guard_effects`, `C:guard not counted`, `C:guard type`.

12.6. **Or-patterns** `p | q`, at any depth, match when either side
does, left first. Both sides bind the same names at the same types
(`C:or-pattern binders`, `C:or-pattern types`), and a side that can
never match is an error (`C:useless alternative`). If the
guard fails, matching goes on with the next arm, not with the arm's
other alternatives (`SX:t_or_guard`).
`SX:t_or_int`, `SX:t_or_ctor`, `SX:t_or_bind`.

12.7. `p as x` also binds `x` to the whole value `p` matched; `as` binds
looser than `|`. `SX:t_as`, `SX:t_as_whole`.

12.8. `function p -> e | …` is `fun x -> match x with p -> e | …`.
`SX:t_function`.

## 13. Tuples, records, lists, global values

13.1. **Tuples** build and destructure: `D:d19_tuple_roundtrip` …
`D:d26_tuple_mixed_types`.

13.2. **Records**: a literal must give every field exactly once, in any
order; `r.f` reads a field. `r.f <- v` replaces the content of a field
declared `mutable f : t` (§13.7); the others never change.
`D:d28_record_access`, `D:d29_record_permuted_lit`,
`D:d32_record_cross_fn`, `D:d35_nested_record`,
`P-rej:record_literal_missing_field`,
`P-rej:record_literal_duplicate_field`, `ST:S6`. In a literal and after
`with`, `x` alone means `x = x`: `EV:pun`, `EV:pun_with`, `EV:pun_mixed`,
`C:short field without a variable`.

13.3. **Lists**: `[]`, `::`, builtins `head`, `tail`, `is_nil`, list
patterns. `S:t36_cons_head` … `S:t40_list_from_helper`,
`E:e28_generic_head_tail`, `E:e29_generic_is_nil`. `head`/`tail` of
`[]` are undefined. *Unpinned.*

13.4. **Global values** `let g = [| c1; c2; … |]`: the right-hand side
must be an array literal of int, float, char or string constants
(`C:bad val RHS`, `C:mixed top-level array`, `STR:t_top_level`),
optionally with its type: `let g : arr[int, 2] = …` (`EV:top_annot`).
It is initialized once, at datapack load; functions read and write it
like a local array, and writes persist across calls, also when the run
that made them fails an assertion. If it is only indexed, it is in
`mcaml:heap __g_<name>`. If it is used as a value anywhere, it is a heap
cell that stays when the run ends (§19.5): `MU:t_table`,
`MU:t_table_again`, `MU:t_weights`, `MU:failed_run`, `SP:arrays that stay`.
One of strings cannot be changed, under any name, because a string made in
a run is gone after it: `C:store in a top-level string array`,
`C:store in one through a parameter`, `C:store in one through data`.
Change an `Array.copy` of it. `S:t41_global_static_idx`, `S:t42_global_dyn_sum`,
`S:t43_global_float`, `P:sp18_global_persists`,
`P-abi:` global val check, `GR` (reads `__g_<name>` storage).

13.5. **`a @ b`** appends two lists, copying `a`. It is not
tail-recursive: stack depth grows with the length of `a`.
`SX:t_append`, `SX:t_append_poly`.

13.6. **`{ r with f = e; … }`** is a new record with the other fields
taken from `r`, which is evaluated once, first. `r` may be a name, a
field or a `!`; parenthesize anything else, calls included. `SX:t_update`,
`SX:t_update_nested`. The type argument of a generic record may change if
every field that mentions it is replaced: `GT:t_update_type`,
`GT:t_update_same`, `C:update that changes a type needs every field of it`.

13.7. **Mutable fields.** `r.f <- v` changes the record itself, so every
name of it sees the change: `MU:t_field`, `MU:t_field_alias`,
`MU:t_read_store_read`, `MU:t_captured_field`, `MU:t_field_in_loop`,
`MU:t_match_then_store` (a pattern reads the fields when it matches).
Each evaluation of `{ … }` and `{ r with … }` is a new record:
`MU:t_twins`, `MU:t_copy`. Generic and recursive records may have mutable
fields: `MU:t_generic`, `MU:t_stack`, `MU:t_cycle`. A record with one is
not a syntactic value (§5.1): `C:value restriction on a mutable field`.
Errors: `P-rej:immutable_field`, `C:field not mutable`,
`C:field of the wrong type`, `C:unknown field assigned`.

## 14. Functions, closures, partial application

14.1. A function has a fixed number of parameters: `let f x y` has two.
Its type is written `int -> int -> int`; a function of one parameter
that returns a function is `int -> (int -> int)`, a different type
(`OF:t_arrow_type`, `C:function type shape`). `let f () = …` has none, and
so has one whose only parameter has type `unit` (`OF:t_unit_param`):
`S:t18_zero_arg_call`. A `()` among other parameters is one of type
`unit` (`OF:t_unit_last`).

A parameter may be a pattern that cannot fail: `let f (a, b) = …` takes one
tuple, `let f { x = a } = …` a record (`OF:t_tuple_arg`,
`OF:t_tuple_nested`, `OF:t_tuple_lambda`, `OF:t_record_param`,
`OF:t_wild_param`, `C:tuple expected`). A result type that is left out is
inferred, `unit` included (`OF:t_unit_result`).

14.1a. **Currying.** `f a b c` gives `f` as many arguments as it takes
and passes the rest to the function it returns, and so on
(`OF:t_returned`, `OF:t_three`, `OF:t_local_chain`); all arguments are
evaluated first, once, left to right (`OF:t_arg_order`). How many each
takes comes from the definition of `f` or, for a parameter, from its
annotation (`OF:t_param_chain`); where neither says, all the arguments go
in one call. Too many is an error: `C:too many arguments`.

14.2. **Lambdas** `fun (x : t) y -> e` capture free variables by value
(locals are immutable, so this is unobservable) and refs by reference
(§9.3). Function-typed parameters are called like functions.
`ST:S3` (same-function, cross-function, multi-hop, ambiguous merge),
`ST2:U1`, `ST2:U2`, `ST2:U4`.

14.3. Closures flow through factory returns, refs and aliases:
`CF:factory_leaf`, `CF:factory_dispatch`, `CF:ref_call`,
`CF:alias_call`. A call through a ref sees the latest value written:
`CF:overwrite_in_loop`. A lambda may capture a closure returned by an
annotated factory: `RG:factory_capture`, `RG:pa_capture`.

14.4. **Partial application.** Calling a function with fewer arguments
yields a closure over the rest; the supplied arguments are evaluated
once, at that point (`OF:t_partial`, `OF:t_partial_once`). It works for
top-level functions, and for local ones and parameters whose definition
or annotation gives the number of parameters (`OF:t_partial_local`,
`OF:t_partial_param`). A top-level function's name is the function as a
value (`OF:t_named_value`,
`OF:t_named_nullary`). `PA:local_pa`, `PA:arg_pa`, `PA:factory_pa`, `PA:multi_rest`,
`PA:zero_supplied`, `PA:eval_once`;
`U:test_partial_app/"under-applied desugars"`,
`"zero-supplied eta-expands"`, `"exact application untouched"`,
`"extra arguments go to the result"`. Functions with `arr[..]` or `mat[..]`
parameters cannot be partially applied
or named as a value (`U:test_partial_app/"array-param target skipped"`).

14.5. **Local functions.** `let g x = e in …` defines a function in an
expression; `let rec g x = … and h y = … in …` one or more that may
call themselves and each other. Without `rec`, `g` inside `e` means an
outer `g`: `SX:t_local_shadow`, `C:local function not recursive`. They
see the enclosing variables, as lambdas do (`SX:t_captures`,
`MU:t_lit_closure`). A call is a direct call and a
self tail call a loop, exactly as for a top-level function
(`SX:t_rec`, `SX:t_deep`); as a value (`f g`, `let h = g`) it is a
closure (`SX:t_local_value`). It may be used at several types (§5.1):
`SX:t_local_poly`, `GT:t_capture`, `GT:t_value`.

14.6. **Functions in data.** A function is a value like any other, so a
tuple, record, constructor or list may hold one: `CD:t_tuple`,
`CD:t_record`, `CD:t_option`, `CD:t_list`, `CD:t_param_type`. In a type,
a function type inside a constructor or tuple needs parentheses:
`Step of (int -> step)`. `r.f a b` calls the function in field `f` of
`r`; `r` is evaluated before the arguments: `CD:t_record`,
`CD:t_nested_call`, `CD:t_two_args`. A type may contain itself through a
function (`CD:t_stream`, `CD:t_state_machine`). Such data may be captured
by lambdas and live across a pause: `CD:t_wrap`, `CD:t_pause`. A call to
a function read out of data is always dispatched at run time (never
specialized), and `MCAML_STRICT_HOT=1` rejects it in a loop: checked by
`tools/sim_check_closures_in_data.py`. Functions cannot be compared:
`C:comparing functions`. Data holding one cannot leave a region, like
any other data (§15.2): `C:function in data leaves a region`.

14.7. **Operators as functions.** `( + )` is the function
`fun a b -> a + b`, and likewise for `+ - * / % mod`, `+. -. *. /.`,
`= <> != < > <= >=`, `&& ||`, `@`, `^` (`STR:t_functions`), `:=`, `|>`, `@@`, `land lor lxor lsl lsr asr`,
and with one argument `!`, `lnot`, `~-` and `~-.`. Write `( * )` with spaces:
`(*` opens a comment. `EV:op_fold`, `EV:op_float`, `EV:op_compare`,
`EV:op_bool`, `EV:op_bits`, `EV:op_append`, `EV:op_apply`. Given all its
arguments it is the operator itself and costs nothing extra
(`EV:op_direct`, `EV:op_at`, `EV:same code`); given one of two, it keeps
that one, evaluated once (`EV:op_partial`, `EV:op_once`). As a value it is
a lambda like any other (`C:operator of the wrong type`,
`C:operator given a wrong argument`, `C:operator given too many arguments`).
`( ! )` and `( := )`: `MU:t_operators`. `( :: )` does not exist, as in
OCaml, and a program cannot define operators. *Unpinned.*

## 15. Regions

15.1. `region (fun () -> e)` evaluates `e` in an arena: list, tuple,
record, ADT and closure cells allocated inside are reclaimed when the
region exits. An `int`, `bool`, `float`, `char` or `unit` result passes
through; an `int list` result is deep-copied into the enclosing arena, and
so is a `string` (`SP:region`).
`S:run_all` checks r01–r04 (primitive result, list copy-out, nesting,
sequential regions), `ST:S1`, `ST:S2`, `ST2:U5` (three nested levels).

15.2. Restrictions (each a compile error):
- regions may appear only in public-entry functions (§19.5) — not in a
  function another function calls, and therefore not in a loop body,
  lambda or local function (all are lifted into helper functions):
  `P-rej:region_public_entry_only`, `P-rej:region_in_for_body`;
- at most 4 nested levels: `P-rej:region_nesting_limit`;
- the result may not be a ref, array, ADT, tuple, record, closure or a list of
  anything but `int`: `P-rej:region_adt_return`,
  `P-rej:region_list_walker_int_only`, `C:string list leaves a region`;
- code run inside a region, in its body or in a function it calls, may not
  store a heap value (string, list, array, ref, tuple, record, ADT, closure)
  into a ref, an array element or a mutable field that may outlive the
  region, since the cell is freed when the region ends
  (`C:string left in an outside ref`, `C:string left in an outside field`,
  `C:string left in an outside array`). Those made inside the region are fine:
  `AR:t_region`, `MU:t_region`, `SP:region and refs`,
  `C:region stores in a mutable field`, `C:region stores a ref in a ref`,
  `C:region stores an array literal`, `C:region stores a matrix row`,
  `C:region stores through an alias`, `C:region stores through a parameter`,
  `C:list kept past its region by a ref`,
  `C:list kept past its region by a callee`, `GT:t_array_region`. Loops,
  local functions, annotations and generic records make no difference:
  `C:region stores in a loop`, `C:region stores through an annotation`,
  `C:region stores in an array of a generic record`,
  `C:region at the top level`. A polymorphic function that stores its
  argument counts as storing such a value, whatever it is called with:
  `C:region calls a polymorphic local function that stores`.

## 16. Floats (Q16.16 fixed point)

16.1. A `float` is a 32-bit int holding the real value × 65536. A
function returning `float` leaves the raw encoding in `$ret`
(`3.0` reads as `196608`): `P:sp22_float_raw`.

16.2. **Literals** round to the nearest encoding
(`P:sp15_float_literal_round`); a literal outside roughly
[−32768, 32768) is a compile error (`P-rej:float_literal_range`).

16.3. **Arithmetic** uses `+. -. *. /.` and `~-.` (§5.4).
`+.`/`-.` are exact int add/subtract (`S:t44_fadd`, `S:t45_fsub`).
`*.` drops the low 8 bits of each operand before multiplying
(`raw(0.1 *. 0.1) = 625`, `S:t48_fmul_lossy`, `S:t47_fmul_exact`,
`U:test_codegen_helpers/"FMult pre-shift sequence"`). `/.` computes
`((a*256) / b) * 256` with floor division (`S:t49_fdiv_exact`,
`S:t50_fdiv_nonexact`), so a dividend of magnitude ≥ 128 overflows
(wraps) — *unpinned*. Negative operands floor identically when folded
and at runtime: `S:t61_fmul_neg_parity`, `S:t62_fdiv_neg_parity`.
`x /. 0.0` is `wrap(x * 65536)` by §7.4 — *unpinned*.

16.4. **Comparisons** compare encodings: `S:t52_fcmp`.

16.5. **Conversions**: `to_float i = i * 65536`, `to_int x = x / 65536`
(floor, so `to_int (-2.5) = -3`), and the free reinterpretations
`raw_of_float` / `float_of_raw`. `S:t51_float_conversions`,
`P:sp14_to_int_floor`.

16.6. `lib/math.mcaml` (plain MCaml, `include` it) provides `relu_f`,
`exp_fixed`, `log_fixed`, `sigmoid_fixed`, `tanh_fixed`, `gelu_fixed`
and friends: `S:t54_relu` … `S:t59_log`, `ST:S5`.

## 16a. Strings, chars and printing

`docs/STRINGS_DESIGN.md` has the reasons, the costs and the runtime.

16a.1. A `string` is an immutable sequence of UTF-16 units, a `char` one of
them. `String.length "é"` is 1 and of an emoji 2 (OCaml counts bytes: 2 and
4): `SP:other units`, `STR:t_length`. A string may be stored, captured,
passed and returned like any other value: in lists, options, records,
arrays, refs and closures (`STR:t_data`, `STR:t_sort`, `STR:t_generic`,
`STR:t_tokens`, `STR:t_string_refs`, `STR:t_closures`,
`STR:t_recursive_refs`, `STR:t_string_arrays`). Changing a ref, field or
element that holds a string leaves every other holder of the old one as it
was: `STR:t_old_values`, `STR:t_copies`. `C:string store`.

16a.2. **Functions.** The names are single words; there are no modules.
`a ^ b` (`STR:t_concat`, `C:join an int`), `String.length`, `s.[i]` =
`String.get s i` (`STR:t_get`, `C:string subscript of an array`),
`String.sub s start length` (`STR:t_sub`), `String.make n c`
(`STR:t_make`), `String.concat sep l`, `Char.code`, `Char.chr`
(`STR:t_chars`), `string_of_int`, `string_of_bool` (`STR:t_of_values`),
`int_of_string_opt` (`STR:t_parse`), `compare`, which gives -1, 0 or 1 on
every type of §5.4 (`STR:t_compare`, `STR:t_compare_others`). They are
functions like any other: passed as values and applied in part
(`STR:t_functions`), and a program may define its own `print_int`.
Wrong arguments: `C:builtin argument`. There is no `string_of_float`, and
a top-level value cannot be a string, only an array of them (§13.4).

16a.3. **Codes.** `Char.code` of the characters 0–255 (Latin-1) is their
Unicode number. Any other unit that `s.[i]` or `compare` meets gets the
next number from 256 up, until the datapack is loaded again: such chars
print, store and compare for equality exactly (`SP:other units`), but
`Char.code` and `<` on them follow the order of first use.
`compare` and `<` on strings go unit by unit, a prefix first, which for
text of codes 0–255 is OCaml's order.

16a.4. **`int_of_string_opt`** accepts an optional `-` and decimal digits
with a value of 32 bits, and gives `None` for anything else. OCaml also
takes `+5`, `0x10` and `1_0`.

16a.5. **Bad positions stop the program**, as a failed `assert` does
(§6.8), with a message that says where and what:
`[MCaml] f.ml:12: position 7 is outside the string (length 3)`. OCaml
raises an exception, which MCaml does not have. `s.[i]` needs
0 ≤ i < length (`SP:get`, `SP:get negative`, `SP:get constant`,
`SP:fail deep`); `String.sub` start ≥ 0, length ≥ 0 and the end inside the
string (`SP:sub`, `SP:sub negative`); `String.make` a count of 0 to
1,000,000 (`SP:make`); `Char.chr` 0 to 255 (`SP:chr`).

16a.6. **Printing.** `print_string`, `print_endline`, `print_int`,
`print_char`, `print_newline`, `Printf.printf`: every player sees the text
in chat. A chat message is a whole line, so text is held until a newline
in the program's own text (`STR:t_hello`, `STR:t_effects`), until
`flush stdout` or `%!` (which therefore end the line, unlike in OCaml:
`SP:flush`, `C:flush`), until the run ends (`SP:open line at the end`) or
until it stops (`SP:assert after output`). A pause (§20.1) does not show
it. A newline inside a value (`print_string s`) stays part of the message.
Printed text is never run or interpreted: `STR:t_like_commands`. Printing
in a top-level `let () = …` happens at load (`SP:load`).

16a.7. **Formats.** `Printf.printf` and `Printf.sprintf` take a literal
format (`C:printf format`) with `%d` = `%i`, `%s`, `%c`, `%b`, `%%`, `%!`,
and no widths (`C:printf width`). `STR:t_printf`, `C:printf argument`,
`C:printf arguments`. With arguments missing it is a function of the rest
(`STR:t_functions`).

16a.8. Any program that uses strings gives the output OCaml gives, apart
from the differences named here: `STR:*` is a valid OCaml program and
its expected output is OCaml's.

## 17. `cmd!`

17.1. `cmd! "text"` is a `unit` expression that emits `text` (escapes
decoded, §2.7) verbatim as one command at that point; inside a branch
it is guarded like any other command. `P:sp24_cmd_verbatim`,
`S:t14_seq_value`; every suite's `pass_one`/`fail_one` counters rely on
it.

17.2. Text is not checked. A `cmd!` may read or write compiler-managed
slots (`$ret`, `$ref_…`), at the user's risk. *Unpinned.*

## 18. Selectors and positions

`@p`, `@e[type=cow]`, `<~, ~1, ~>` have types `sel` and `pos`; they
resolve at compile time and are inert at runtime (no command uses
them). Write selectors and coordinates inside `cmd!` strings instead.
`P:sp19_sel_pos_inert`.

## 19. Runtime contract (ABI)

These are the names compiled code shares with the game and with `cmd!`
text. Under `MCAML_NESTED_FILES=1` helper files move into folders
(`layout.ml`); the names below are the default flat ones.

19.1. **Scoreboard.** All integers live in the objective `vars`
(created by the packager's `init`). Notable score holders:

| Holder | Role | Pinned by |
| --- | --- | --- |
| `param_0`, `param_1`, … | arguments; the caller sets them before `function mcaml:<f>`, the callee copies them to locals on entry | `MR` (checker sets `param_N`), `ST:S8` |
| `$ret` | return value, written on exit by every function returning a non-`unit` value; after a `unit` function it is unspecified (see D10) | every checker reads `$ret` |
| `$r0`, `$r1`, … | register-allocated locals, one pool shared by all functions | `U:test_codegen_helpers/*` |
| `$ref_<name>_<N>` | refs in a fixed place (§9.4) and compiler loop carriers (`$ref_sr_…`) | `P-abi:` ref slot |
| `$busy`, `$budget…` | the scheduler: 1 while a run is paused; the tick's command budget (§20.1, §20.2) | `YU`, `MR` |
| `$arr_result`, `$arr_set_val` | scratch for macro array getters/setters | `S:t24_arr_dyn_get`, `S:t26_arr_dyn_set` |
| `$objpool_next` | heap bump pointer | `tools/sim_check_phase_d.py`/`_e.py` (`$objpool_next = 0` after a run) |
| `$ok`, `$sl`, `$sm`, `$sn`, `$sh`, `$sk`, `$str2` | string runtime scratch (`$str2` is the constant 2) | `verify/strings/fuzz.py` |
| `$c256`, `$c65536`, `$fmul_t` | float-lowering constants/scratch | `U:test_codegen_helpers/"FMult pre-shift sequence"` |
| `$region_save_<k>_*`, `$apply_arg_<i>` | region snapshots, closure-dispatch arguments | `S:run_all` r01–r04, `ST:S3` |

19.2. **Values.** Every value is one int: `int`/`bool`/`float` as
above, `char` as its code, `unit` as 0, and every heap value (string, list,
tuple, record, ADT, closure, array, ref) as a **handle** — an index into a
storage list. `[]` is the handle −1: `P:sp20_nil_handle`. Heap cells are
compounds in `mcaml:objpool cells` (`{tag:…, h:…, t:…}` for cons,
`{tag:…, f0:…, …}` for ADTs/tuples/records, `{tag:0, f0:…}` for a ref,
`{a:[…]}` for an array, `{s:"…"}` for a string). The first cells stay between
runs: the top-level arrays used as values, then the string literals. Constructor tags are decl-order indices.
*Cell layout unpinned beyond the nil sentinel.*

19.3. **Storage.**
- `mcaml:heap <aid>` — arrays in a fixed place (`arr3`, …) and globals
  (`__g_<name>`): `U:test_codegen_helpers/"primitive builders"`,
  `P-abi:` global val check, `GR`.
- `mcaml:objpool cells` — the heap. Top-level arrays used as values are its
  first cells, in source order.
- `mcaml:rt lits` — what those cells hold between runs.
- `mcaml:stk frames` — call frames (§19.4).
- `mcaml:tmp args` — macro arguments (`args.idx`) for dynamic indexing.
- `mcaml:tmp cell` — a copy of the heap cell being read; valid only until
  the next call or cell copy: `U:test_cell_share`.
- `mcaml:region_tmp objpool` — region copy-out staging.
- `mcaml:rt` — written at load: string literals (`lits`), the characters
  (`tab`, `codes`), `bool`. `mcaml:out line` — text waiting for its
  newline. `mcaml:tmp j` — scratch of joins.

19.4. **Calls.** A call is `function mcaml:<f>` after setting
`param_N`. Physical `$rN` slots are shared, so a non-tail call whose
caller has live slots goes through a per-call-site helper
`<f>_call<N>.mcfunction` that pushes the live `$rN` onto
`mcaml:stk frames`, calls, restores and pops; a branch condition around
the call is set to its known value instead. Tail calls, to the function
itself, to another function or through a closure, push no frame: they are
`return run function …` (MCaml packs require Minecraft 1.21.11). `MT:hop_deep`,
`MT:known_conds_test`,
`S:t16_fib_nontail`, `ST:S7`, `U:test_codegen_cfg/"self-TTail emits return run"`.
*The frame layout is unpinned.*

19.5. **Public entries and the heap reset.** A *public entry* is a
top-level function that no other function calls (after inlining).
When the program uses the dynamic heap anywhere, every public entry
empties `mcaml:objpool` (and resets its bump
pointer) before returning, except for the string literals and the top-level
arrays that live there (§13.4), whose contents it keeps, so a heap handle returned to chat is
dangling: entry points should return primitives. The `$objpool_next = 0` post-run assertion in
`tools/sim_check_phase_d.py` and `tools/sim_check_phase_e.py`.

19.6. **Loading.** `tools/pack_datapack.py` writes `init.mcfunction`
(objective, storage roots, `$c256`) and wires `init`, then
`__globals_init` (the initializer of string literals, `__strings_init`, and
of global values, which ends by running
the top-level statements, §1.6; when present), to
`#minecraft:load`. *Packager output unpinned by the canary;
`tools/MANUAL_TEST.md` is the in-game check.*

19.7. **Reserved names.**
- The function name `init` is rejected (the packager owns
  `init.mcfunction`): `C:reserved name`. Under
  `MCAML_NESTED_FILES=1`, `rt` is reserved as well. *`rt` unpinned.*
  `__main` is reserved in a program with top-level statements (§1.6).
- Score holders starting with `$` and `param_<digits>` are
  compiler-owned; user code cannot name them (identifiers cannot start
  with `$`), but `cmd!` text can. `$ref_` slots are touched only by the
  user's own ref operations (§9.4).
- Storage namespace `mcaml:` and every runtime helper file name
  (`cons_head`, `obj_tag`, `obj_f<k>`, `obj_set_f<k>`, `obj_cell`, `apply`,
  `apply_jump`, `apply_dispatch_<k>`, `__str_*`, `__strings_init`,
  `<aid>_get`/`_set`, `__globals_init`, `__fail`, `__abort`, `__assert<N>`,
  `region_*`, `<f>_call<N>`,
  `<f>__body`, `<f>__cont<N>`, `<f>__arm<N>`, `<f>__for<N>`,
  `<f>__lam<N>`) are effectively reserved but **not enforced** (D9).

## 20. Ticks

20.1. **Pausing.** A run that uses up the tick's command budget
(`MCAML_TICK_COMMANDS`, §20.4) pauses and resumes on the next tick, at
any call depth: every caller continues after the call it was in, with
that call's real result. Loops, recursion (through closures too) and
the pieces of a split function (§20.3) are the points where a run can
pause; one run's budget covers everything it calls, and a new run starts with
a full one. `YU`, `TK`, `MR`, `S:async_sum`, `ST:S8`.

20.2. **Results of a paused run.** The `/function` command that started
a run returns when the run first pauses. `$busy` is 1 while a run is
paused; once it is not 1, `$ret` is final. Only one run can be paused at
a time: calling a public entry point meanwhile is refused with a message
and changes nothing. Values the run needs (its slots, refs, heap and
parameters) survive the pause, whatever a player writes to `param_N`.
The rest of the run executes as the server, so `@s` and `~` in a `cmd!`
do not keep their executor and position. `YU` (the `@s` rule was
observed on a server and is *unpinned*).

20.3. **tick_split.** A function whose chain cost, called functions
included, exceeds `MCAML_TICK_BUDGET` (default 50000, scaled by §20.4)
is cut into `<file>__cont<N>` continuations, each of which can pause
before it starts. Arm files are never cut. `TK`,
`U:test_cost/"tick_split cuts by chain cost"`, `"callees count"`,
`U:test_tick_split/"arm file never split"`, `"parent counts arm bodies"`,
`U:test_srcloc/"tick_split ignores comments"`.

20.4. **Command-chain limit (`max_command_sequence_length`).** Vanilla aborts a chain after a fixed
number of executed commands (65536 by default; failed `execute` guards
count). The packager raises the limit to 10,000,000. `sim/sim.py`
emulates the limit: `CL`. `--chain-limit N` (or `MCAML_CHAIN_LIMIT=N`;
the flag wins) tells the compiler which limit to plan for, default 65536:
unless set explicitly, `MCAML_TICK_COMMANDS` is 60000/65536 of it and
`MCAML_TICK_BUDGET` 50000/65536. Every tick of a run
stays under the limit (`TK`); functions of other packs called from a
`cmd!` are not counted.
`U:test_cli`, `U:test_tick_budget`, `U:test_tick_split`.

## 21. Unpinned rules

Rules above that no test pins (candidates for future tests):

- Function signatures naming later-declared types (§1.3).
- Integer literal range (§2.3, D1).
- Builtin arity diagnostics (§5.7).
- Tail calls to other functions use stack depth (§6.6).
- `head`/`tail` of `[]` (§13.3).
- `/.` overflow and `/. 0.0` (§16.3).
- Unchecked `cmd!` text touching compiler slots (§17.2).
- Heap cell layout, frame layout, packager output (§19.2–19.6).
- The `$ret`-across-yield hazard and tick_split end-to-end (§20.2,
  §20.3).

## 22. Discrepancies

Places where code and existing documentation disagree, or where the
behaviour looks unintended. None was changed by this document.

- **D1. Integer literals are not range-checked.** `3000000000` compiles
  to `scoreboard players set … 3000000000`, which vanilla refuses to
  parse, so the whole function fails to load. Float literals are
  checked (§16.2).
- **D2.** *(Closed: float matrix literals work, `MU:t_float_matrix`.)*
- **D3. README feature list** says first-class functions are
  "uncurried, no partial application"; explicit partial application
  exists (§14.4) and the same README documents it further down.
- **D4. README** describes `list` as "cons list of ints"; lists are
  polymorphic (`float list`, `t list`), bare `list` = `int list` (§4.4).
- **D5. README regions** omit the public-entry-only rule, the 4-level
  limit and the int-list-only copy-out (§15.2).
- **D6. Stale comments.** `knormal.ml` says `to_int` "truncates" — it
  floors (§16.5). (The `codegen_helpers.ml` FDiv comment about sim.py's
  `/= 0` was corrected.)
- **D7. Stale counts.** README says `verify_canary.py` runs "five"
  suites and the script's docstring says ten; it runs twelve.
  `sim_check_suite.py`'s docstring says 64 checks; it asserts 66.
- **D8. Duplicate top-level function names compile silently**; the later
  definition's file wins (`let f () = 1` then `let f () = 2`: `f ()` is 2).
- **D9. User functions named like runtime helpers** (`cons_head`,
  `obj_tag`, `apply`, `__globals_init`, `<f>_call1`, …) silently share a
  file with the helper (known, noted in `CLAUDE.md` under `layout.ml`);
  only `init` (always) and `rt` (nested layout) are reserved.
- **D10. `$ret` after a `unit` function.** `CLAUDE.md` says every
  function writes `$ret` on exit; a `unit` function whose result comes
  from `cmd!` (`let u () : unit = cmd! "say x"`) leaves `$ret` untouched,
  while one ending in `()` writes 0.
- **D11. Static out-of-range indices** (`let a = [| 1; 2 |] in a.(5)`)
  compile without complaint and evaluate as §10.5 describes (0 for a
  read). `sim/sim.py` now models vanilla here (it used to crash with
  `IndexError`); rejecting constant out-of-range indices at compile
  time is an open frontend question.
- **D12.** *(Closed: arrays from `Array.make` can be aliased, stored
  and returned.)*
