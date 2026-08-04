#!/usr/bin/env bash
# The full type-count pipeline, start to viewer:
#   1. dune build @check       — produces every module's .cmt
#   2. type_table/bin/main.exe — reads them, writes type_table.json
#   3. run the profiled binary — writes babel_trace.json (joined against
#      type_table.json, so the "types" rows come out resolved)
#   4. viewer/serve.sh         — builds + serves the UI (blocks; Ctrl-C stops it)
#
#   run_pipeline.sh                    # profiles demo/demo.exe (default)
#   run_pipeline.sh demo/pipeline.exe  # profiles a different %profile'd binary
#   PORT=9000 run_pipeline.sh          # forwarded straight to viewer/serve.sh
set -euo pipefail
cd "$(dirname "$0")"

TARGET="${1:-demo/demo.exe}"

echo "== 1/4  dune build @check =="
dune build @check

echo "== 2/4  type_table =="
dune exec type_table/bin/main.exe -- -o type_table.json

echo "== 3/4  running $TARGET =="
PROFILE_TRACE="$PWD/babel_trace.json" \
PROFILE_TYPE_TABLE="$PWD/type_table.json" \
  dune exec "$TARGET"

echo "== 4/4  viewer =="
exec viewer/serve.sh
