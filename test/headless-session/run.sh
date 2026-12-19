#!/usr/bin/env bash
# Black-box tests for the `headless-session` CLI command (NDJSON protocol).
#
# HeadlessSession is compiled into the `cli` executable rather than a library,
# so haz3ltest cannot link it; this script drives the built cli.bc.js through
# node exactly like ./hazel --built does and prints one section per behaviour.
# Dune compares the output against expected.txt.
#
# Only protocol rows (lines starting with `{`) are kept: the CLI also prints
# SLOW PARSE diagnostics from tutorial initialisation, which are not part of
# the session protocol.
set -u

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
: "${CLI_JS:?set by dune}"
: "${POLYFILL:?set by dune}"

session() {
  node -r "$POLYFILL" "$CLI_JS" headless-session "$1" "$2" | grep '^{'
}

echo "== case 1: tools lists the structural tools =="
session "$DIR/room.hz" "$DIR/tools.ndjson"

echo "== case 2: look reports the open named hole =="
session "$DIR/room.hz" "$DIR/look.ndjson"

echo "== case 3: update_definition at revision 0 fills the hole =="
echo "== case 4: stale expected_revision 0 is refused; look shows revision 1 unchanged =="
session "$DIR/room.hz" "$DIR/conflict.ndjson"

echo "== case 5: expected_revision \"next\" follows the live revision (r0, then r1) =="
session "$DIR/room.hz" "$DIR/next.ndjson"

echo "== case 6: a nested hole is open but not addressable by name =="
session "$DIR/room_nested.hz" "$DIR/look.ndjson"

echo "== case 7: a malformed JSON line is refused and the session continues =="
session "$DIR/room.hz" "$DIR/malformed.ndjson"
