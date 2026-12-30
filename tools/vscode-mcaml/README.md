# vscode-mcaml

Syntax highlighting for `.mcaml` files in VS Code, a client for the MCaml
language server (see [Language server](#language-server)), and a debugger
that runs MCaml programs in the repo's Minecraft simulator (`sim/sim.py`).

Highlights:

- **Keywords** — `let`/`in`, `fun`, `if`/`then`/`else`, `match`/`with`/`of`,
  `type`, `for`/`to`/`do`/`done`, `ref`, `val`, `region`, `cmd!`
- **Built-in types** — `int`, `float`, `bool`, `char`, `string`, `unit`, `sel`, `pos`, `arr`,
  `mat`, `list`, `array`; type variables (`'a`); function-type arrows
  (`int -> int`)
- **Definitions** — top-level `let name x y = ...` and `type name = ...` names
- **ADTs & patterns** — capitalized constructors (`Circle`, `Node`), match-arm
  `|`, wildcard `_`, cons `::`
- **Records** — `{ x = 1; y = 2 }` braces and `.field` access
- **Operators** — `:=`, `!`, `|>`, `&&`/`||`, comparisons, integer and
  float-dotted arithmetic (`+.` `-.` `*.` `/.`), `%`, `^`, `~` coordinate
  prefixes
- **Literals** — Minecraft selectors (`@a`, `@e[...]`, …), `(* block
  comments *)`, strings and chars with escapes, the holes of a `printf`
  format, integer and float numerics

## Debugging (debug type `mcaml`)

The extension contributes a debugger: VS Code starts `sim/dap.py`, a Debug
Adapter Protocol front end over the step debugger `sim/debug.py`. It needs
`python3` on the PATH, a built compiler (`./mcaml` at the repo root), and
the extension loaded from inside the repo (the symlink install below): the
adapter is found at `../../sim/dap.py` relative to this folder.

`.vscode/launch.json`:

```json
{
  "version": "0.2.0",
  "configurations": [{
    "type": "mcaml",
    "request": "launch",
    "name": "Debug test_all driver",
    "program": "${workspaceFolder}/scripts/tests/test_all.mcaml",
    "function": "driver",
    "args": [5],
    "cwd": "${workspaceFolder}"
  }]
}
```

`program` is compiled with `MCAML_DEBUG_INFO=1` first (into `outDir`, or a
temporary directory); or omit it and point `outDir` at an existing
`MCAML_DEBUG_INFO=1` build. Other attributes: `env` (extra compile
environment, e.g. `{"MCAML_LOOP_ITER_LIMIT": "2"}`), `chainLimit`
(maxCommandChainLength per top-level run; 0 = unlimited, 65536 = stock
vanilla), `noDebugInfo`, `stopOnEntry`, `compiler`.

What works: line and function breakpoints (a line with no code of its own,
e.g. one holding only a variable, shows as unverified), continue, step
over / into / out, **step back and reverse continue** (by deterministic
replay, see `sim/debug.py`), the call stack as logical MCaml functions
(helper files fold into their function; tail calls replace the frame), a
Locals scope by source name and a Scores scope with every raw score,
hover and Debug Console evaluation (`n`, `$r0`, `param_0`, `!r` for a
ref). Text the program `say`s appears in the Debug Console. Overrunning
maxCommandChainLength stops as an exception ("Chain limit reached") with
the stack intact; continuing drops the rest of the chain, as vanilla does.
Pause is not supported (the engine is synchronous).

## Language server

`lsp/mcaml_lsp.ml` (built by `dune build` at
`_build/default/lsp/mcaml_lsp.exe`) runs the compiler front end (include
expansion, lex, parse, alpha, partial application, for-lifting, typing,
k-normalization) on every open/change and provides:

- **Diagnostics** — the compiler's located lexer/parser/type errors and
  the lowering (knormal) rejections, as `./mcaml` reports them.
- **Hover** — the type of the identifier under the cursor: top-level
  functions and vals, parameters, `let` binders, pattern variables, `for`
  indices (`let`s inside a `for` body are not typed by the front end and
  show nothing).
- **Go to definition** — the binder of a local, or the definition of a
  top-level function/val (also in an `include`d file).

It speaks LSP over stdio, so any LSP client works. To enable it here:

```
cd tools/vscode-mcaml
npm install                        # fetches vscode-languageclient
```

then set `mcaml.server.path` in VS Code settings to the absolute path of
`_build/default/lsp/mcaml_lsp.exe` (or put `mcaml_lsp.exe` on `PATH`).
`mcaml.server.enable: false` turns it off. Without `npm install` the
extension still highlights and shows a one-time warning.

`tools/test_lsp.py` drives the server through a scripted session
(`verify_canary.py` runs it).

## Install (local dev)

Symlink or copy this directory into your VS Code extensions folder:

```
ln -s "$PWD" ~/.vscode/extensions/vscode-mcaml-0.1.0
```

Then reload VS Code. Open any `.mcaml` file (e.g. `scripts/tests/stress_test.mcaml`).

## Package as `.vsix` (optional)

```
npm install -g @vscode/vsce
cd tools/vscode-mcaml
vsce package
```

Produces `vscode-mcaml-0.4.0.vsix`, installable via
`code --install-extension vscode-mcaml-0.4.0.vsix`.
