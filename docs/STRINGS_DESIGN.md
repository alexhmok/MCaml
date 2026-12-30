# Strings and output for MCaml: measurements and design (phase 1)

Tags: **[M]** measured on a server, **[R]** read from the 26.3 jar (javap), **[A]** assumed, not tested.
Servers: 26.3 and 1.21.4 for everything; 1.21.5, 1.21.6, 1.21.10, 1.21.11 for contents, escapes and printing. No jar for
1.21-1.21.3, so nothing is measured there. No client was connected: printing was read back with `bossbar set … name
<component>` + `bossbar list`, which takes the same component argument as `tellraw`. The `tellraw` forms were only checked to load.
Scripts: `verify/strings/proto.py` (the runtime below, working) and `verify/strings/fuzz.py`. The timing and probe scripts were not kept.

## 1. Recommendation

- A string is **one NBT string in an ordinary heap cell, `{s:"…"}`, in `mcaml:objpool cells`**; the value is the cell's index.
- **Literals are static cells** at the bottom of the pool, loaded once: using one is a single `scoreboard players set`.
- **A char is an int code**, at compile time and at run time.
- **`^` inserts the contents in one macro line and then checks the length**; if the check fails, an escaping slow path runs.
- **Printing uses `"interpret":1`**, the one form found that prints raw text on all six versions.
- Runner-up: (b), a list of one-character strings. (c), int codes, is out: printing 20 chars costs 134 commands.

## 2. Costs [M]

Commands are vanilla's chain cost, found by lowering the chain-limit game rule until the last command was dropped; they include
staging the arguments and copying the result, and are the same on both versions. µs = best of 12 runs of 400 calls minus
round trip, 26.3 / 1.21.4, macro line cached. Repeat runs differed by up to about 2x (more on a cold server): rough only.
"20" and "100" are string lengths.

| Operation | (a) one string | (b) list of chars | (c) list of codes |
|---|---|---|---|
| literal, static cell | 1 cmd, 0.7/1.6 µs | same | same |
| literal, new cell each time | 3, 1.7/5.1 | not timed | not timed |
| print, 20 | 4, 4.2/8.9 | 4, 15/12 | 134, 270/272 |
| print, 100 | 4, 3.5/4.3 | 4, 60/15 | 608, 994/1150 |
| concat, 20+20 | 21, 8.4/32 | 10, 9.3/12 | 10, 7.4/12 |
| concat when text has `"` or `\`, 20+20 | **677, 709/884** | 10 | 10 |
| length | 6, 2.0/5.9 | 6, 4.1/4.3 | 6, 2.9/4.1 |
| equality of two strings, 20 | 10, 5.1/10 | 10, 9.4/7.5 | 10, 7.2/8.6 |
| equality with a literal (cell copied first) | 6, 6.5/6.0 | - | - |
| `compare`, 20, long common prefix | 147, 58/134 | not built | not built |
| `compare`, 100 | 185, 121/135 | not built | not built |
| `s.[i]` as a code | 19, 9.4/11 | 14, 11/8.3 | 8, 3.7/4.6 |
| `String.sub`, 5 chars | 14, 7.5/8.0 | 47, 29/30 | 47, 24/36 |
| `string_of_int 12345` | 6, 4.0/5.3 | 51, 38/62 | not built |
| `int_of_string` (no option cell) | 9, 6.7/6.8 | needs a join first | needs a join first |
| code to 1-char string | 8, 4.0/6.1 | - | - |

With 64 different handles in turn (macro cache misses) (a) takes, 26.3 / 1.21.4: print 14/31, concat 21/76, length 9/31, eq 19/39 µs.

Why (a): printing, substring and int conversion are the common operations, and player text arrives as one NBT string. (b) wins
only on `^` of text with quotes or backslashes, and on indexing. A hybrid is unnecessary: the operations that need characters
(`compare`, the slow join) split on demand inside their helper. A rope (list of chunks) was rejected without measuring: equal
strings could have different chunks, so `=` would stop being one command.

## 3. Safety [M]

Macro substitution inserts a string's raw contents, unquoted. Lists and compounds are inserted as escaped SNBT: a compound
round-tripped for all 13 test contents. Substitution is single-pass: contents `$(b)` stay text. Contents reach a macro line in
exactly three places:

| Line | Why it is safe |
|---|---|
| `$data modify storage mcaml:objpool cells[-1].s set value "$(a)$(b)"` | The command and target are fixed before the first hole, and the value starts with `"`. An unescaped `"` in the contents ends the literal early; what follows is a parse error, so the line does not run. A `\` either fails or is an escape, and every escape yields fewer characters than it takes. So **length(result) = length(a) + length(b) holds only if the text went in unchanged**. |
| `$execute store success score $ok vars run scoreboard players set $arr_result vars $(s)` | Only an integer parses there, and nothing may follow it. |
| `$… data get storage mcaml:rt codes."$(c)"` | `c` is one UTF-16 unit; `"` and `\` are handled before the line. |

The argument for the first line is reasoning; the fuzz supports it: 69 pairs (random text with `" \ ' { } $( § é 日`, plus
`\`+`n`, `\u004`+`1`, 300 chars+`"` with 40 backslashes) gave the exact concatenation on 26.3, 1.21.5 and 1.21.4. `=` (all pairs),
`compare` (pairs in codes 0-255), length, and a random `s.[i]` (codes 0-255) agreed with Python too.

Per character: `'`, `$(`, `§`, emoji, raw newline: fast path. `"`, `\`: slow path. An emoji is 2 units; cutting one in half gives a
lone surrogate, shown as `?`. Slow path: split into characters, replace `"` and `\` by their 4-times-escaped form, join 16 at a
time in 4 rounds (each round removes one level). About 12 commands per character plus 200 (from the code; one point measured).
It holds 65536 characters.

Large strings work in memory (200000 chars), but over 65535 bytes the world save logs `Failed to write NBT String`. This matters
only if the world is saved while such a string is alive.

## 4. Text components and versions [M]

What a storage component shows for the string `q"z`:

| Component | 1.21.4 | 1.21.5 - 1.21.11 | 26.3 |
|---|---|---|---|
| no `interpret`, or `false` | `q"z` | `q"z` | **`'q"z'`** (SNBT, quoted) |
| `"plain":true` | `q"z` | `q"z` | `'q"z'` (plain only drops colours [R]) |
| `"interpret":true` | parsed as JSON: `{"text":"PWN"}` shows `PWN` | raw | raw |
| **`"interpret":1`** | **raw** | **raw** | **raw** |

So the form in the task, `"interpret":false`, prints quotes on 26.3. `1` works because 1.21.4's JSON reader does not take a number
as a boolean and falls back to false, while the newer NBT reader takes it as true, and there a string tag *is* a literal text
component. The explanation is partly [A]; the results are measured, including contents `{"text":…}`, `["x","y"]`, `{"selector":"@e"}`
and `""`. A Mojang change could break it, so it gets a server test per version. The fallback is an overlay.

- Same syntax everywhere: JSON with quoted keys, `\n \" \\ \u00e9`, `score` components, `separator`, `[]` paths. An absent path
  prints nothing. No overlay is needed for printing.
- With `interpret`, an int tag prints nothing on 1.21.5+, so ints go through `score` or `string_of_int`.
- A list mixing ints and strings is impossible on 1.21.4 (the append is dropped), so the line buffer holds strings only.
- **SNBT `\n` and `\u…` do not load before 1.21.5** (the whole file is lost). A raw newline inserted by a macro works on 1.21.4,
  1.21.5 and 26.3. So the newline is kept in `mcaml:rt nl`, and literals containing one are written `$… {s:"a$(nl)b"}`.
- `nl` itself: `data modify storage mcaml:rt nl set value "\n"` in the pack; for formats <= 70 an overlay whose init reads it from an
  item modifier (`set_custom_data`, JSON `"\n"`) on a temporary item display. Works on 1.21.4. **That file must exist only in the
  overlay**: on 26.3 my test version of it (which also had a `"\r"` entry) made the entire `/reload` fail.

## 5. Memory

- `{s:"…"}` sits in `objpool` with its index as handle, so polymorphism, closures, `string list`, `option`, refs, pauses and
  region truncation work with no new mechanism.
- **Literals.** `__strings_init` (load tag, after `init`) stores the program's distinct literals in `mcaml:rt lits` and copies them to
  cells 0..K-1. The end-of-invocation reset, still 2 commands, becomes:
  `data modify storage mcaml:objpool cells set from storage mcaml:rt lits` + `scoreboard players set $objpool_next vars K`.
  Repeating this reset restored the literals [M]. Its time grows with the literals' total size [A]. Without literals K = 0 and the old
  two lines stay, so other programs are byte-identical and their `$objpool_next = 0` checks hold.
- Region marks are always >= K, so a region never frees a literal.
- **Out of a region**: a `string` result is allowed: copy `s` to `mcaml:tmp`, truncate, append a new cell; a handle below the mark is
  returned unchanged. No walker. `string list` stays rejected, as other non-int lists are.
- A string returned by an entry point dangles after the reset, like every heap value; print it instead.
- **Arrays branch** (`feat/ocaml-arrays`, e4bfd7d; that worktree is in the middle of a merge): an array is an objpool cell `{a:[…]}`,
  and the `scratch`/`permheap` pools are removed. Strings should share the pool, handles, reset and `region_check.ml` (a string is a
  heap value there), but not the element representation. Its two-index getter pattern (`args.arr`, `args.idx`) fits too.
  Land arrays first: both change lexer, parser, `cfg.ml`, `cost.ml`, `dce.ml`, `typing_*` and `knormal.ml`.

## 6. Generated commands (as in `proto.py`; helpers are shared files)

`stage k v` = `execute store result storage mcaml:tmp args.k int 1 run scoreboard players get v vars` (2 commands).
`alloc` = `scoreboard players operation $arr_result vars = $objpool_next vars` + `scoreboard players add $objpool_next vars 1`.
`j` = `mcaml:tmp j`, private to one helper call. A call is `function mcaml:X with storage mcaml:tmp args`, then `d = $arr_result`.

```
literal      scoreboard players set d vars <k>
a ^ b        stage a, b; str_cat:
             $data modify storage mcaml:tmp j.a set from storage mcaml:objpool cells[$(a)].s      (same for b)
             data modify storage mcaml:objpool cells append value {s:""}
             function mcaml:str_cat_go with storage mcaml:tmp j          (the "$(a)$(b)" line of section 3)
             lengths: $sl = len j.a + len j.b;  $sm = len cells[-1].s
             execute unless score $sl vars = $sm vars run function mcaml:str_cat_slow;  alloc
length       $execute store result score $arr_result vars run data get storage mcaml:objpool cells[$(idx)].s   (no scale: it fails)
a = b        $data modify storage mcaml:tmp j.a set from storage mcaml:objpool cells[$(a)].s
             $execute store success score $arr_result vars run data modify storage mcaml:tmp j.a set from … cells[$(b)].s   (1 = differ)
a = "lit"    obj_cell copy (shared), then: execute store success score d vars if data storage mcaml:tmp cell{s:"lit"}
String.sub   append {s:""}; $data modify storage mcaml:objpool cells[-1].s set string storage mcaml:objpool cells[$(a)].s $(i) $(j)
s.[i]        the same into j.c (cleared first), then str_code: `"` -> 34, `\` -> 92, else codes."$(c)"; unknown -> interned
of_int       append {s:""}; execute store result storage mcaml:tmp j.i int 1 run scoreboard players get n vars
             data modify storage mcaml:objpool cells[-1].s set string storage mcaml:tmp j.i;  alloc
int_of_…opt  copy s to j.s; $ok = 0; the line of section 3; then Some/None from $ok
String.make 1 c / %c    $data modify … cells[-1].s set from storage mcaml:rt tab[$(idx)]
compare      binary search for the common prefix (two `set string` and one compare per step), then the codes of the next characters
```

`a ^ b ^ c` and `sprintf` become one n-way join: a helper per shape with the constant pieces written in, e.g.
`"x=$(a), y=$(b)"`, and the constant length added to the check [A: only the 2-way join was built].

## 7. Language semantics; differences from OCaml

- Types `string`, `char`. `=`, `<>`, `<`…, `compare` on int, float, char and string; not in polymorphic code, as today. `<>` is new
  (`!=` stays, structural). Precedence of `^`: with `@`, right associative. `String.length`, `s.[i]`, `String.sub`, `String.make`,
  `string_of_int`, `string_of_bool`, `int_of_string_opt`, `Char.code`, `Char.chr`. String and char patterns become `=` guards.
  Strings are immutable.
- **Length and index count UTF-16 units**, not bytes: `String.length "é"` is 1 (OCaml: 2), an emoji 2 (OCaml: 4).
- **No exceptions.** `s.[i]` outside gives `'\000'`; `i <= -2` counts from the end, like arrays. `String.sub` outside gives `""`; a
  negative start is not reliably caught (`set string … -2 3` works).
- `int_of_string_opt` [M]: accepts `5 -5 007 -0` and exactly the 32-bit range. `None` for `+5`, `0x10`, `1_0`, `" 5"`, `"5 "`, `""`.
  OCaml accepts the first three of those.
- **Chars.** Table `tab`/`codes` for 1-255 (Latin-1), one command each to load; tested on 26.3, 1.21.5, 1.21.4. Code 0 is `""`; 10 is
  filled from `nl`; 13 is empty (a raw CR would end the line in the file). A unit outside the table, met by `s.[i]` or `compare`, gets
  the next free code from 256 up, so `=`, printing and storing it stay exact, but `Char.code` is not its Unicode number and `compare`
  orders such characters by first use. The codes last until `/reload`. `Char.chr n` with n unassigned gives `""`.
- `compare` is OCaml's order for text in 0-255.
- Format strings must be literals: `%d %i %s %c %b %% %!`. Widths, flags, `%f`, `%x`: compile error for now. Too few arguments: a
  function, by the existing partial application.

## 8. Output

- To `@a`. `@s` is lost after a pause.
- **Chat is line based, so text is held until a newline.** Text without a newline is appended as strings to `mcaml:out line`; the next
  newline prints buffer and text as one message and clears the buffer.
- Flushed also at the end of the run (in the epilogue of the public entry, with the heap reset), and by `flush stdout`,
  `print_newline`, `%!`. **Not at a tick pause**: the pause is invisible to the program, and flushing would split lines at random
  places. The later dialog input must flush before it waits, so a prompt is visible.
- A newline inside a run-time string stays in the message and starts a new line there; the message appears at the next flush.
- If no print in the whole program leaves a line open, buffer, clear and flush are not generated.

```
print_endline "hi"               tellraw @a {"text":"hi"}
Printf.printf "%s: %d\n" s n     stage a s
                                 function mcaml:<f>__fmt<N> with storage mcaml:tmp args
   <f>__fmt<N>:                  $tellraw @a ["",{"storage":"mcaml:objpool","nbt":"cells[$(a)].s","interpret":1},": ",
                                   {"score":{"name":"$r3","objective":"vars"}}]
with an open line possible       …["",{"storage":"mcaml:out","nbt":"line[]","separator":"","interpret":1}, …]
                                 data modify storage mcaml:out line set value []
```

Only handles enter this macro line, and no string is built. `%d` needs no staging; `%c` reads `mcaml:rt tab[$(c)]`; `%b` picks one of
two static literals.

**Escaping constant text** (compile time). In components: JSON `\" \\ \n`, `\u00XX` for control characters, `$` as `\u0024` in macro
lines. In NBT: `\"` and `\\` only; newline by `$(nl)`; in macro lines a constant `$(` as `$(dl)(` with `dl` = `"$"`. [A: `\u0024` and `dl`]

**Generated text is scanned by later passes.** `Cost.cmd_cost`, `Cost.refs`, `Dfe`, `Yield_unwind.rewrite` and `Layout` look for
`function mcaml:X`, ` run `, `if`, `store` in lines, so `print_endline "function mcaml:main"` would count as a call. In components,
write the `:` after `mcaml` as `\u003a` and the space after such words as `\u0020`; NBT literals live only in `__strings_init` and join
helpers, which the scanners must treat as opaque.

## 9. Passes and tools

| Part | Change |
|---|---|
| CFG | `IStrLit d text` (numbered at emission, so only used literals are stored), `IStrJoin d pieces`, `IStrEq`, `IStrCmp`, `IStrLen`, `IStrNth`, `IStrSub`, `IStrOfInt`, `IIntOfStr`, `IStrOfChar`, `IPrint pieces newline`. Copy propagation may turn a literal operand into constant text. |
| dce, local_cse | All pure except `IPrint` (kept, never merged or moved). Strings have no identity, so CSE may merge even allocating ones. `=` must never become an int comparison of handles. |
| LICM, SR, unroll, SROA | Nothing hoisted at first; clone and rename like other instructions. |
| cell_share | `IStrLen` and `= "lit"` read the shared cell copy (`cell.s`). Helpers use `j`, not `cell`, so they do not invalidate it. |
| tick_split | Staging uses `mcaml:tmp args`, already recognised. String helpers must never be split. |
| cost | Prices from section 2. Helper loops are priced once, so the slow join and `compare` subtract their real cost from `$budget`. |
| inline, call windows | Size = emitted lines; helpers touch no `$rN`. `__fmt` files name the caller's slots, so they are made after register allocation, per function. |
| closures, monomorphize | Nothing: a string is one int. |
| main.ml | `compute_entry_info`: string instructions use the heap; an open line also needs the epilogue. |
| for_lift, region_check | String and char types; a string is a heap value. A literal could be exempt; not at first. |
| dfe, layout | Root `__strings_init`; helpers go to `rt/`, `__fmt<N>` into the function's folder. |
| sim.py | SNBT string escapes (its parser misreads `"ab\"c"` today; tested), strict parse failure, `set string`, length by `data get`, quoted path keys, component rendering, a `chat` list recorded even without players. The largest single piece. |
| debug.py, dap.py | Show text and chars: needs the variable's type in `debuginfo.json`. |
| repl.py | Print `string`/`char` results: evaluate, print, then reset. Server mode cannot see `tellraw`; use the bossbar method. |
| fuzzer, oracle | String type, UTF-16 semantics, chat compared; alphabet with `" \ ' $( é 😀`. |
| warn, mcfmt, LSP | Hint for `cmd! "tellraw …"` optional; format `'a'`, `s.[i]`, `^`; types in hover; reset the new tables. |
| packager | `nl`, `tab`, `codes`, `mcaml:out` in init; overlay for formats <= 70. |

## 10. Implementation order (each step ends with the canary green and string-free programs byte-identical)

1. sim.py: escapes, `set string`, components, `chat`. Test: run `proto.py`'s files in sim and on servers with the same results.
2. Lexer, parser, types, formatter: literals, chars, `^`, `.[ ]`, `<>`. Test: errors, format round trip. (After arrays land.)
3. Literals, `__strings_init`, reset, `print_endline`/`print_string`/`print_int`, buffer, packager. Test: chat in sim; pack loads on 1.21.4, 1.21.5, 26.3.
4. `Printf.printf`. Test: pieces, escapes, text that looks like commands.
5. `=`, `<>`, length, patterns, `string_of_int`, `int_of_string_opt`.
6. `^`, n-way join, `sprintf`, slow path. Test: `fuzz.py`'s pairs in sim and on servers.
7. `s.[i]`, `String.sub`, `Char.*`, `String.make`, `compare`.
8. Region results, pauses inside string programs, tiny budgets, cuts every 4 commands.
9. Fuzzer and oracle, debugger, REPL, LSP; SPEC section and pins.

## 11. Risks

- `"interpret":1` relies on version-specific leniency (section 4). Test each supported version; fall back to an overlay.
- 1.21-1.21.3 are unmeasured, `tellraw` to a real player is untested, and how chat shows `\n` and an empty line is [A].
- A stock world with a 65536 limit: one slow join of roughly 5000 characters exceeds a chain by itself. Packed worlds use 10,000,000.
- Text scanned as commands (section 8) could miscompile silently; it needs its own tests.
- Merge conflicts with the arrays branch in the frontend.
