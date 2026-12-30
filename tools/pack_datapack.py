#!/usr/bin/env python3
"""Package an MCaml `-o` build directory into a loadable Minecraft datapack.

See plans/mcaml-datapack-packaging.md for the design.

Usage:
    python tools/pack_datapack.py --input build/ --name mcaml_test \
        --output dist/mcaml_test.zip
    python tools/pack_datapack.py --input build/ --name mcaml_test \
        --output dist/mcaml_test/

Output mode is picked from the path: trailing `/` or no extension → directory
pack; `.zip` → zipped pack.
"""

import argparse
import json
import os
import shutil
import sys
import tempfile
import zipfile
from pathlib import Path

# Supported data pack formats. MIN: 1.21.11 (94), the first release that
# calls the command-chain game rule `max_command_sequence_length`; an older
# game would drop init.mcfunction for that line (one unparsable line makes
# vanilla drop the whole file). MAX: the newest format tested on a real
# server (26.3 = 121; see verify/diff_server.py `packed`). Packs from
# format 82 on declare `min_format`/`max_format` only: `supported_formats`
# is rejected there.
MIN_FORMAT = 94
MAX_FORMAT = 121


def pack_mcmeta() -> dict:
    return {
        "pack": {
            "description": "MCaml compiled output",
            "min_format": MIN_FORMAT,
            "max_format": MAX_FORMAT,
        }
    }


# Vanilla counts EVERY command in a function chain against
# max_command_sequence_length (default 65536), including `execute if/unless`
# lines whose conditions fail. MCaml's guard-chain codegen emits exactly
# such lines — a compiled if/match dispatch runs its full command count
# no matter which arm is taken — so one scheduled step of a nontrivial
# program can exceed the vanilla limit and silently stop mid-chain
# (observed: graph-viz bfs_step froze after ~25 loop iterations at
# 65536 commands). Raise the rule at load. Overridable/skippable via
# --chain-length.
CHAIN_LENGTH_DEFAULT = 10_000_000
CHAIN_LENGTH_LINE = "gamerule max_command_sequence_length {n}\n"

INIT_MCFUNCTION = """\
scoreboard objectives add vars dummy
data modify storage mcaml:stk frames set value []
data modify storage mcaml:tmp args set value {}
data modify storage mcaml:objpool cells set value []
data modify storage mcaml:scratch cells set value []
data modify storage mcaml:permheap cells set value []
data modify storage mcaml:region_tmp objpool set value []
data modify storage mcaml:region_tmp scratch set value []
scoreboard players set $objpool_next vars 0
scoreboard players set $scratch_next vars 0
scoreboard players set $permheap_next vars 0
scoreboard players set $c256 vars 256
"""

LOAD_JSON = {"values": ["mcaml:init"]}

# Phase G: when a compiled build contains __globals_init.mcfunction,
# the load tag must fire it after `init` so top-level val arrays are
# populated in storage before any user function can read them. Absent
# the file, the load tag is unchanged (canary-safe).
LOAD_JSON_WITH_GLOBALS = {"values": ["mcaml:init", "mcaml:__globals_init"]}

DETERMINISTIC_DATE = (2000, 1, 1, 0, 0, 0)


def die(msg: str) -> None:
    print(f"pack_datapack: error: {msg}", file=sys.stderr)
    sys.exit(1)


def collect_mcfunctions(input_dir: Path) -> list[Path]:
    """Every .mcfunction under input_dir, as paths RELATIVE to it, sorted.
    Subfolders are kept: an MCAML_NESTED_FILES=1 build puts helpers in
    per-function folders (fib/call1.mcfunction is `mcaml:fib/call1`) and
    runtime helpers in rt/."""
    files = sorted(p.relative_to(input_dir) for p in input_dir.rglob("*.mcfunction")
                   if p.is_file())
    if not files:
        die(f"no .mcfunction files in {input_dir}")
    # Only the top-level file is `mcaml:init`, the synthesized loader.
    if Path("init.mcfunction") in files:
        die(f"refusing to overwrite existing init.mcfunction in {input_dir} "
            "(reserved for the synthesized load function)")
    return files


def build_tree(staging: Path, name: str, input_dir: Path, sources: list[Path],
               chain_length: int = CHAIN_LENGTH_DEFAULT) -> None:
    pack_root = staging / name
    fn_dir = pack_root / "data" / "mcaml" / "function"
    tag_dir = pack_root / "data" / "minecraft" / "tags" / "function"
    fn_dir.mkdir(parents=True)
    tag_dir.mkdir(parents=True)

    (pack_root / "pack.mcmeta").write_text(
        json.dumps(pack_mcmeta(), indent=2) + "\n"
    )
    init_text = INIT_MCFUNCTION
    if chain_length > 0:
        init_text = CHAIN_LENGTH_LINE.format(n=chain_length) + INIT_MCFUNCTION
    (fn_dir / "init.mcfunction").write_text(init_text)
    has_globals = Path("__globals_init.mcfunction") in sources
    load_json = LOAD_JSON_WITH_GLOBALS if has_globals else LOAD_JSON
    (tag_dir / "load.json").write_text(
        json.dumps(load_json, indent=2) + "\n"
    )
    for rel in sources:
        (fn_dir / rel).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(input_dir / rel, fn_dir / rel)


def emit_directory(staging_pack: Path, output: Path) -> None:
    if output.exists():
        shutil.rmtree(output)
    output.parent.mkdir(parents=True, exist_ok=True)
    shutil.copytree(staging_pack, output)


def emit_zip(staging_pack: Path, output: Path) -> None:
    output.parent.mkdir(parents=True, exist_ok=True)
    if output.exists():
        output.unlink()
    entries: list[tuple[str, Path]] = []
    for path in staging_pack.rglob("*"):
        if path.is_file():
            arc = path.relative_to(staging_pack).as_posix()
            entries.append((arc, path))
    entries.sort(key=lambda e: e[0])
    with zipfile.ZipFile(output, "w", zipfile.ZIP_DEFLATED) as zf:
        for arc, path in entries:
            info = zipfile.ZipInfo(arc, date_time=DETERMINISTIC_DATE)
            info.compress_type = zipfile.ZIP_DEFLATED
            info.external_attr = 0o644 << 16
            zf.writestr(info, path.read_bytes())


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--input", required=True, type=Path,
                    help="MCaml -o output directory")
    ap.add_argument("--name", required=True,
                    help="datapack name (root dir name inside the pack)")
    ap.add_argument("--output", required=True, type=Path,
                    help="output path: .zip for zipped pack, dir for loose")
    ap.add_argument("--chain-length", type=int, default=CHAIN_LENGTH_DEFAULT,
                    help="command-chain game rule (max_command_sequence_length) "
                         "set by init.mcfunction at "
                         f"load (default {CHAIN_LENGTH_DEFAULT}; 0 = leave "
                         "the game rule untouched)")
    args = ap.parse_args()

    if not args.input.is_dir():
        die(f"--input {args.input} is not a directory")

    sources = collect_mcfunctions(args.input)

    raw = str(args.output)
    zip_mode = raw.endswith(".zip")
    if not zip_mode and not (raw.endswith("/") or args.output.suffix == ""):
        die(f"--output {args.output}: use a .zip extension or a directory path")

    with tempfile.TemporaryDirectory() as td:
        staging = Path(td)
        build_tree(staging, args.name, args.input, sources, args.chain_length)
        staging_pack = staging / args.name
        if zip_mode:
            emit_zip(staging_pack, args.output)
        else:
            emit_directory(staging_pack, args.output)

    print(f"wrote {args.output}")


if __name__ == "__main__":
    main()
