# vscode-mcaml

Syntax highlighting for `.mcaml` files in VS Code, and a debugger that runs
MCaml programs in the repo's Minecraft simulator (`sim/sim.py`).

Highlights:

- **Keywords** — `let`/`in`, `fun`, `if`/`then`/`else`, `match`/`with`/`of`,
  `type`, `for`/`to`/`do`/`done`, `ref`, `val`, `region`, `cmd!`
- **Built-in types** — `int`, `float`, `bool`, `unit`, `sel`, `pos`, `arr`,
  `mat`, `list`, `darr`; type variables (`'a`); function-type arrows
  (`int -> int`)
- **Definitions** — top-level `fun name(...)` and `type name = ...` names
- **ADTs & patterns** — capitalized constructors (`Circle`, `Node`), match-arm
  `|`, wildcard `_`, cons `::`
- **Records** — `{ x = 1; y = 2 }` braces and `.field` access
- **Operators** — `:=`, `!`, `|>`, `&&`/`||`, comparisons, integer and
  float-dotted arithmetic (`+.` `-.` `*.` `/.`), `%`, `~`/`^` coordinate
  prefixes
- **Literals** — Minecraft selectors (`@a`, `@e[...]`, …), `(* block
  comments *)`, double-quoted strings with escapes, integer and float
  numerics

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

Produces `vscode-mcaml-0.3.0.vsix`, installable via
`code --install-extension vscode-mcaml-0.3.0.vsix`.
