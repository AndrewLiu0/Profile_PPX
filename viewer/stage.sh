#!/usr/bin/env bash
# Build the release viewer bundle and stage the static site into _site/ —
# the one artifact both distribution paths use: GitHub Pages publishes it
# as the hosted drag-and-drop page, and serve.sh serves it locally with a
# trace beside it during development.
#   viewer/stage.sh            # stages _site/ (page only, no trace)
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
# Page only: a trace left by an earlier serve.sh run must never ride
# along (serve.sh re-adds the local one right after staging).
rm -f "$STAGE"/babel_trace.json

# Cache-bust the script URL with the bundle's checksum: a browser that
# cached an old bundle under the bare name can never serve it for this
# index, even before serve.sh's no-cache headers kick in.
V=$(cksum "$STAGE"/main.bc.js | cut -d' ' -f1)
sed "s/main\.bc\.js/main.bc.js?v=$V/" viewer/index.html > "$STAGE"/index.html
