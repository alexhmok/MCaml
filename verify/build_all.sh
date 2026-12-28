#!/bin/sh
# Build every canary suite without the tick passes into $1/<name>/.
set -e
REPO=$(cd "$(dirname "$0")/.." && pwd)
S=$1
rm -rf "$S"; mkdir -p "$S"
build() { name=$1; shift; mkdir -p "$S/$name"
  (cd "$REPO" && cat "$@" | MCAML_NO_TICK_SPLIT=1 MCAML_NO_TICK_GUARD=1 "${MCAML_BIN:-_build/default/src/main.exe}" -o "$S/$name" >/dev/null) || { echo "FAIL $name"; exit 1; }; }
build suite lib/math.mcaml scripts/tests/mc_test_suite.mcaml
build d lib/math.mcaml scripts/tests/mc_test_suite_phase_d.mcaml
build e lib/math.mcaml scripts/tests/mc_test_suite_phase_e.mcaml
build s1 lib/math.mcaml scripts/tests/stress_test.mcaml
build s2 lib/math.mcaml scripts/tests/stress_test_2.mcaml
build graph scripts/demos/graph_world.mcaml scripts/demos/graph_algos.mcaml
build multirun scripts/tests/multirun_guard.mcaml
build nestedref scripts/tests/test_nested_ref.mcaml
build closure scripts/tests/test_closure_flow.mcaml
build partial scripts/tests/test_partial_app.mcaml
build regr scripts/tests/regression_optimizer_closures.mcaml
for d in "$S"/*; do echo "$(basename "$d") $(ls "$d" | wc -l)"; done
