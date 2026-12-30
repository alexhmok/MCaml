# Strings and output for MCaml

Status: decided 2026-12-29. Built and tested: the simulator's text model and the runtime (`src/string_rt.ml`: every command and
helper file below). Not started: the language side, section 10, which waits for the everyday-syntax branch (`feat/wave1`).

Tags: **[M]** measured on vanilla servers, **[S]** chain cost counted by `sim.py`, whose cost model was measured on a server,
**[A]** assumed, not tested. No client was connected: printing was read back with `bossbar set … name <component>` +
`bossbar list`, which takes the same component as `tellraw`; the `tellraw` forms were only checked to load.

Test: `verify/strings/fuzz.py` runs the runtime's own output (`verify/strings/gen.ml`) on hostile strings, in the sim (canary)
and with `--server --mc-version V` on a server, comparing results with Python and the sim's state with the server's.
Seeds 5, 6 and 7 on 26.3 and on 1.21.11: 8285 operations on each, none wrong, no difference between sim and server (in 689 of
them the scratch storage was too long to read back, so only results, scores and chat were compared).

## 1. Decisions

- A string is **one NBT string in an ordinary heap cell, `{s:"…"}` in `mcaml:objpool cells`**; the value is the cell's index.
- **Literals are static cells** 0..K-1, loaded once: using one is a single `scoreboard players set`.
- **A char is an int code.** Length and positions count **UTF-16 units**.
- **A bad position stops the program** with file, line and what was wrong, as a failed `assert` does. Negative positions are bad.
- Text goes to `@a`, one message per line: it is held until a newline.
- Format strings must be literals. A string may leave a region.
- **The oldest supported game is 1.21.11** (data format 94). That removed the game-rule overlay, a newline overlay and the
  `"interpret":1` trick: plain `true` prints raw text on 1.21.11 and 26.3 [M], and every constant can use `\n` and `\uXXXX`.

## 2. Why one string, not a list of characters [M]

Commands and best-case µs per call on 26.3, phase-1 prototype (repeat runs differed by up to 2x):

| Operation, 20 characters | one string | list of chars | list of codes |
|---|---|---|---|
| print | 4, 4.2 µs | 4, 15 µs | 134, 270 µs |
| `^`, 20+20 | 21, 8.4 µs | 10, 9.3 µs | 10, 7.4 µs |
| `s.[i]` | 19, 9.4 µs | 14, 11 µs | 8, 3.7 µs |
| `String.sub`, 5 chars | 14, 7.5 µs | 47, 29 µs | 47, 24 µs |
| `string_of_int 12345` | 6, 4.0 µs | 51, 38 µs | not built |

Printing, substrings and number conversion are the common operations, and text from players arrives as one NBT string.

## 3. Costs of the runtime [S]

Commands, with staging the arguments, the check and copying the result. "Price" is `String_rt.price`, what the scheduler charges
up front; loops charge what they use beyond that to `$budget` themselves. The fuzz checks that price + charges >= cost.

| Operation | Cost | Price |
|---|---|---|
| literal | 1 | 1 |
| length | 6 | 6 |
| `a = b` / `a <> b` | 10 / 9 | 10 / 9 |
| `a = "lit"`, cell already copied (`cell_share.ml`) | 2 | 2 |
| `compare` | 19-152, median 68 | 106 |
| `s.[i]`, `s.[3]` | 15, 14; first use of a unit above 255: up to 28 | 33, 32 |
| `String.sub s i n` | 16; constant positions 12 | 17, 13 |
| `string_of_int`, char to string | 6 | 6 |
| `int_of_string_opt`, without the option cell | 6, 9 for a number | 9 |
| `Char.chr` | 3 | 4 |
| `String.make n c` | 16-115 for n = 0-333 | 57 |
| `a ^ b`; `a ^ a ^ b` | 17; 20 | 145; 149 |
| `sprintf "x=%s, y=%s\n"`; `"%d:%d"` | 17; 15 | 145; 143 |
| `print_endline "hi"`; of a string | 1; 4 | same |

**The position checks**: one test on `$arr_result` in `s.[i]` and one in `String.sub` (2 commands: the condition is charged, and
the "nothing happened" value must be set first); `String.make` and `Char.chr` test the number's range (1). The prototype had no
checks and took 19 for `s.[i]` and 14 for `String.sub`; the rewrite takes 15 and 16, or 14 and 12 with constant positions.

**Joins are priced for the slow path**, so a `^` of plain text is charged about 8 times what it uses. That only makes a pause
come earlier. If it shows in practice, leave the slow path out of the price and let it charge itself.

**Slow join** (a text holds `"` or `\`): about 40 commands for each such character, plus about 60. 20 quotes + 300
backslashes: 13416. The prototype split every character: 677 for two 20-character texts with one quote, now about 75-120.

## 4. Safety

Macro substitution inserts a string's raw contents; substitution is single-pass, so contents `$(b)` stay text. A line that does
not parse makes the call fail before it starts, and the caller goes on [M]: hence a "nothing happened" value before each such call.
Contents reach a macro line in three places.

**Between quotes, in a join.** The helper `__str_g<N>` first stores every text under its key and compares with its arguments:

```
$data modify storage mcaml:tmp j.x set value {h0:"$(h0)",h1:"$(h1)"}
execute store success score $sk vars run data modify storage mcaml:tmp j.x set from storage <the arguments>
$execute if score $sk vars matches 0 run data modify storage mcaml:objpool cells append value {s:"x=$(h0), y=$(h1)"}
```

If the comparison finds them equal, every text went in as it is. In a text with `"` or `\` the quoted value is cut short or
shortened by an escape, so it is wrong, and only a second entry for the same key could repair it. With two texts there is no room
for one: the line is only as long as the compound itself needs, or 2 characters longer if the other text could stand without quotes.
For more texts this is an argument, not a proof: the fuzz has such attempts (`",h0:"",h1:"` and others), and 7 million
random lines of up to 5 texts made of quotes, backslashes and keys, tried on the sim's parser, gave none. A miss would store a
wrong text; it could not run a command, because the command and its target come before the first text. Numbers go in unquoted.
Texts that fail the comparison take `__str_slow`.

**The slow join** halves the texts until each part survives quoting or is a single `"` or `\`, which is stored escaped. It joins
16 parts per round, in up to 4 rounds (65536 parts), with the escapes doubled once per round to come.

**As a number**, in `int_of_string_opt`: only an integer parses there. **As a quoted key**, one unit long, in the code lookup.

**Positions** are written `0$(i)`: `05` is 5, while `0-2` does not parse, so a negative position can never count from the end [M].
`String.sub s i n` passes `i` and `i+n`; an overflow makes the sum negative.

**Constant text** (`String_rt.quote`) is one quoted form for values, filters, components and macro lines. `$` is `\u0024`. Our own
passes search finished lines for ` run `, `if`, `store`, `function mcaml:X`, `return `, so the space around such words is
`\u0020` and the `:` after `mcaml` is `\u003a`: `print_endline "function mcaml:main"` is not a call.

**`s.[i]` cannot mistake a character for "outside".** The result is -1 unless the call set it; every unit has a code >= 0. NUL is
code 0 and a real one-unit string, different from `""`; a unit outside the table gets a number (section 6).

Strings over 65535 bytes work in memory, but the world save logs `Failed to write NBT String` if one is alive then.

## 5. Memory

- A string is an objpool cell, so polymorphism, closures, lists, arrays, `option`, refs and pauses need no new mechanism.
- `__strings_init` (load tag, after `init`) fills `mcaml:rt lits` (the literals), `tab` and `codes` (section 6). The end-of-run
  reset stays two commands: `cells set from storage mcaml:rt lits`, `$objpool_next` = K. A program without strings keeps the old two.
- Region marks are always >= K, so a region never frees a literal.
- A string leaves a region by a copy: save `s`, truncate, append a new cell; an index below the mark is returned unchanged.
- A string returned by an entry point dangles after the reset, like every heap value; print it instead.

## 6. Language semantics; differences from OCaml

- `string`, `char`. `=`, `<>`, `<`…, `compare` on int, float, char and string. Operands whose type is still unknown are taken to be
  int, as today, so a parameter compared with another needs an annotation. `^` is right associative, at the level of `@`.
- `String.length`, `s.[i]`, `String.sub`, `String.make`, `String.concat`, `string_of_int`, `string_of_bool`, `int_of_string_opt`,
  `Char.code`, `Char.chr`. Strings are immutable.
- **Units**: `String.length "é"` is 1 (OCaml: 2), an emoji 2 (OCaml: 4). Half an emoji shows as `?`.
- **Stops** where OCaml raises: position < 0 or >= length in `s.[i]`; `String.sub` outside the string or with a negative length;
  `String.make` with a negative count or more than 1,000,000; `Char.chr` outside 0..255.
- `int_of_string_opt` [M]: `5 -5 007 -0` and exactly the 32-bit range. `None` for `+5`, `0x10`, `1_0` (OCaml takes these), `" 5"`, `""`.
- **Codes**: 0-255 are Latin-1. Any other unit met by `s.[i]` or `compare` gets the next number from 256 up, until the next
  `/reload`. `=`, storing and printing such a char are exact, but `Char.code` is not its Unicode number and `compare` orders these
  units by first use. For text in 0-255 `compare` is OCaml's order.
- Formats: `%d %i %s %c %b %% %!`. Widths, flags, `%f`, `%x`: compile error for now.

## 7. Output

- Text after the last constant newline is appended to `mcaml:out line`; the next print with a newline shows both as one message.
- Also shown at the end of the run, before a stop's message, and by `flush stdout`, `print_newline`, `%!`. **Not at a tick pause**: the
  program does not see one, and lines would break at random places. A dialog that waits for input must flush first.
- A newline inside a run-time string stays in the message, which appears at the next constant newline or flush.
- If no print in the program leaves a line open, `may_be_open` is false and nothing about the buffer is generated.

```
print_endline "hi"            tellraw @a "hi"
Printf.printf "%s: %d\n" s n  stage s; function mcaml:__str_m<N> with storage mcaml:tmp args
  __str_m<N>                  $tellraw @a ["",{"storage":"mcaml:objpool","nbt":"cells[$(h0)].s","interpret":true},": ",
                                {"score":{"name":"$r3","objective":"vars"}}]
```

Only indexes enter this line; no string is built, and text shown is never parsed. The file names the caller's slots, so it is made
after register allocation.

## 8. Stopping

`nth ~fail`, `sub ~fail`, `make ~fail`, `char_of_int ~fail` run `fail` under one condition, and it must leave the function:
`return run function mcaml:__assert<N>`, from the mechanism of `assert` (`src/assertion.ml`: `__fail` returns 1, every caller
returns, `__abort` clears up a tick later). The file's body is `String_rt.failure_body`: held text, then for instance

```
[MCaml] demo.ml:12: position 7 is outside the string (length 3)
[MCaml] demo.ml:12: String.sub: positions 2 to 9 are not in the string (length 5)
```

It reads the operands from where the failed operation staged them, so it costs nothing until it runs.

## 9. The runtime module

`String_rt` returns command lists; it knows nothing of the CFG. `reset ()` starts a program, each operation notes the helpers it
needs, and `files ~budget` returns those (named `__str_*`, shared; `~budget:(Some "$budget")` makes the loops charge themselves).
`join d pieces` is the n-way join: `^` chains, `String.concat` of known parts, `sprintf`. One join of any number of texts and
numbers has one shape file per sequence of constants, shared by all sites. Scratch: `mcaml:tmp args`, `mcaml:tmp j`, `$arr_result`,
`$ok`, `$sl $sm $sn $sh $sk`; none survives an operation. Helpers must not be cut by `tick_split`: they are not checkpoints.

## 10. Plan for the language side (after `feat/wave1` is merged)

File by file, against `feat/wave1` a224881. Each step ends with the canary green and string-free programs byte-identical.

**A. Syntax and types**

| File | Change |
|---|---|
| `lexer.mll` | `'a'`, `'\n'`, `'\''`, `'\\'`, `'\xHH'`, `'\ddd'` → `CHAR of int`, before `tyvar` (`'a'` is longer than `'a`, so the longest match decides). `String.` and `Char.` names as one `ID`, like `Array.`. `.[` → `DOTLBRACK`. `Printf.printf`, `Printf.sprintf`. `read_string`: `\xHH`, `\ddd`, `\'`, `\` + newline. `CARET` exists. |
| `parser.mly` | `string`, `char` types (as identifiers in `typ`, not keywords, so old programs may still use the names). `simple DOTLBRACK seq_expr RBRACK` → `App ("String.get", …)` at the bracket. `CARET` joins `AT` in `%right AT ATAT`. `CHAR` in `simple` and in patterns; `STRING` in patterns. `( ^ )` in the operator section. |
| `ast.ml` | `TString`, `TChar`; `Char of int`; `PChar`, `PStr`; `Cat of expr * expr`; `Format of fmt * piece list * expr list`. `Str` exists. |
| `desugar.ml` | Reads a format literal into pieces; too few arguments become a lambda. `print_string`, `print_endline`, `print_int`, `print_newline`, `flush` become `Format`. Marks `option` as used for `int_of_string_opt`. |
| `alpha`, `partial_app`, `for_lift`, `closure_spec`, `erase` | Pass the new nodes through. |
| `typing_infer.ml` | `Str` → `TString` (drop the error). The functions of section 6 next to `Array.make` (type, arity table, "not a value"). `Eq`…`Geq` accept `TString`, `TChar`; the operand type of each such node goes in a side table keyed by the node (typing can run twice: reset it where `bind_types` is reset). |
| `typing_patterns.ml` | `PChar` like `PInt`; `PStr` as an infinite signature. |
| `erase.ml` | Reads that table: comparisons of strings become `App ("__str_eq" / "__str_compare", …)`; `Char` → `Int`, `Char.code` → its argument. |
| `region_check.ml` | Nothing for the store rule: a string is not a plain value there, so it is a heap value. |
| `mcfmt.ml`, `lsp/`, `tools/vscode-mcaml` | Print chars, `.[ ]`, `^`; types in hover; grammar. |

**B. Lowering**

| File | Change |
|---|---|
| `knormal.ml` | `Str s` → `KStrLit`, flattening `Cat` chains and `Format` into one `KStrJoin` / `KPrint` with constant pieces merged; the rest one `KStrOp`. String patterns → `=` tests. |
| `cfg.ml` | Five instructions: `IStrLit of vreg * string`; `IStrOp of vreg * strop * vreg list * int option` (`strop` = length, eq, ne, compare, nth, sub, of_char, make, chr, of_int, to_int; the int is the failure site); `IStrJoin of vreg * piece list`; `IPrint of piece list`; `IFlush`. Extend `def`, `uses`, `map`, `show`. |
| `cfg_build.ml`, `codegen_cfg.ml` | One arm each; codegen calls `String_rt` with the slots. Literal numbers are given at emission, so only used literals are stored. `Slot` → `Const` where the operand is an `IConst` in the block. |
| `codegen_cfg.ml` | `IRegionExit` with `TString` (copy, section 5) and `TChar` (primitive). |
| `dce.ml` | Removable when unused: `IStrLit`, and `IStrOp` without a failure site. Kept: ops that can stop, `IStrJoin` (like `ICons`), prints. |
| `local_cse`, `licm`, `sroa`, `unroll`, `inline` | No merging or hoisting at first. The inliner's size of a join is its staging. |
| `cell_share.ml` | `=` with a literal reads the shared copy (`equal_text`). The other operations write `args` and `j`, not `cell`, so they keep it; an op that allocates does not change existing cells. |
| `cost.ml` | `String_rt` uses `Cost`, so the CFG estimate gets its prices for the new instructions through a hook that `codegen_cfg.ml` sets (`String_rt.price` of their commands). |
| `assertion.ml` | `sites` holds a kind besides the position: `Assert` or a `String_rt.failure`; `files` uses `failure_body` for the latter. |
| `tick_split.ml` | Never cut a `__str_*` file; keep `mcaml:tmp args` staging with its call (it does already). |
| `main.ml` | `compute_entry_info`: string instructions use the heap. `reset_cmds` = `String_rt.reset_pool k`. End of a public entry: `flush` if a line may be open. Add `String_rt.files` as shared files and `__strings_init` as a root; `Dfe.sweep_files` roots. Mirror in `dev_trace/tracer.ml`. |
| `yield_unwind.ml` | Leave `__str_*` files out of the call sites it rewrites: they never pause. |
| `tools/pack_datapack.py` | `__strings_init` in the load tag after `init`. |

**C. Tools**: `debug.py`/`dap.py` show text (type in `debuginfo.json`); `repl.py` prints string and char results; fuzzer and oracle
get strings with UTF-16 semantics and compare the chat; SPEC section with pins.

Order: A with literals and prints; then B for literals, `IPrint`, reset, packer; then equality, length, conversions, patterns; then
joins and `sprintf`; then positions, `compare`, region results; then C.

Check first: that expression nodes keep their identity from typing to `erase` (the side table of A needs it), and how the
`MCAML_YIELD_UNWIND=0` build should stop (`assert` only leaves the function there).

## 11. Open risks

- `tellraw` to a real player is untested, and how chat shows `\n` and an empty line is [A].
- In an unpacked world with the 65536 limit a slow join of about 1600 quotes or backslashes exceeds the chain by itself. Packed
  worlds use 10,000,000.
- A later game version could change `interpret`; the server run of the fuzz would show it.
