#!/usr/bin/env bash
# The whole demo loop in one shot: profile the demo into
# babel_trace.json, then build, stage and serve the viewer on it. A
# second run merges into the existing trace (every shelf gains a
# baseline); delete babel_trace.json for a fresh, baseline-free one.
#   ./demo.sh              # http://localhost:8000
#   PORT=9000 ./demo.sh
set -euo pipefail
cd "$(dirname "$0")"

# The viewer is the report here: PROFILE_QUIET skips the runtime's
# per-call console blocks (stderr stays open for real errors), and
# stdout — the demo's own result lines — goes to /dev/null.
PROFILE_QUIET=1 PROFILE_TRACE="$PWD/babel_trace.json" dune exec demo/demo.exe >/dev/null

# Re-firing this script should never trip over its own previous server:
# free the port before serve.sh checks it.
PORT="${PORT:-8000}"
fuser -k "$PORT"/tcp 2>/dev/null && sleep 0.3 || true

exec viewer/serve.sh
