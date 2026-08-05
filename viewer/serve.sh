#!/usr/bin/env bash
# Stage the viewer with the freshest trace and serve it — the local dev
# loop. The build + staging live in stage.sh, shared with the Pages
# deploy, so the page served here is byte-for-byte the hosted one.
#   viewer/serve.sh            # http://localhost:8000
#   PORT=9000 viewer/serve.sh
set -euo pipefail
cd "$(dirname "$0")/.."

viewer/stage.sh
STAGE=_site

if [ -f babel_trace.json ]; then
  cp babel_trace.json "$STAGE"/
else
  echo "note: no babel_trace.json at the repo root — the viewer will show its empty state."
  echo "      generate one with: PROFILE_TRACE=\$PWD/babel_trace.json dune exec demo/demo.exe"
  rm -f "$STAGE"/babel_trace.json
fi

PORT="${PORT:-8000}"
if ss -ltn 2>/dev/null | awk '{print $4}' | grep -q ":$PORT\$"; then
  echo "error: port $PORT is already in use by:" >&2
  ss -ltnp 2>/dev/null | grep ":$PORT " >&2 || true
  echo "free it (fuser -k $PORT/tcp) or pick another: PORT=8001 viewer/serve.sh" >&2
  exit 1
fi

echo "serving http://localhost:$PORT"
# Plain `python3 -m http.server` sends no Cache-Control, so browsers
# heuristically cache stale bundles; this handler marks everything
# no-cache so a plain refresh always revalidates.
cd "$STAGE" && exec python3 -c '
import http.server, sys

class Handler(http.server.SimpleHTTPRequestHandler):
    def end_headers(self):
        self.send_header("Cache-Control", "no-cache")
        super().end_headers()

http.server.ThreadingHTTPServer(("", int(sys.argv[1])), Handler).serve_forever()
' "$PORT"
