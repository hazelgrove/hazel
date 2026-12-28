#!/bin/bash
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
sha256sum -c inputs.sha256
if command -v google-chrome >/dev/null; then echo "Driver would switch to system Chrome. Record the changed browser first." >&2; exit 1; fi
export PLAYWRIGHT_BROWSERS_PATH="$root/browsers" GAP=65 CASE="chain${1:-400}"
mkdir "$root/$CASE-$2"
cd "$root/$CASE-$2"
mkdir site
tar xzf "$root/bundle.tgz" -C site
python3 -m http.server 8386 --bind 127.0.0.1 --directory site >serve.log 2>&1 &
server=$!
trap 'kill "$server" 2>/dev/null || true' EXIT
sleep .3
kill -0 "$server"
"$root/.pw/bin/python" -u "$root/cross/matched.py" >browser.log 2>&1
