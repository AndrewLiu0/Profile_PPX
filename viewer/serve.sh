#!/usr/bin/env bash
# Build the viewer, stage it with the freshest trace, and serve it.
#   viewer/serve.sh            # http://localhost:8000
#   PORT=9000 viewer/serve.sh
set -euo pipefail
cd "$(dirname "$0")/.."

# release profile: 2.4MB minified bundle vs the 94MB dev artifact —
# the dev bundle leaves the page blank for ~10s while it parses
dune build --profile release viewer/main.bc.js

STAGE=_site
mkdir -p "$STAGE"
chmod -R u+w "$STAGE" 2>/dev/null || true
cp viewer/style.css "$STAGE"/
cp _build/default/viewer/main.bc.js "$STAGE"/
chmod u+w "$STAGE"/main.bc.js

# Cache-bust the script URL with the bundle's checksum: a browser that
# cached an old bundle under the bare name can never serve it for this
# index, even before the no-cache headers below kick in.
V=$(cksum "$STAGE"/main.bc.js | cut -d' ' -f1)
sed "s/main\.bc\.js/main.bc.js?v=$V/" viewer/index.html > "$STAGE"/index.html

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
