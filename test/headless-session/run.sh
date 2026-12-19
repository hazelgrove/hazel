#!/usr/bin/env bash
# Black-box tests for the `headless-session` CLI command (NDJSON protocol).
#
# HeadlessSession is compiled into the `cli` executable rather than a library,
# so haz3ltest cannot link it; this script drives the built cli.bc.js through
# node exactly like ./hazel --built does and prints one section per behaviour.
# Dune compares the output against expected.txt.
#
# stdout of the session must be PURE NDJSON: one JSON object per line,
# nothing else.  Diagnostics (e.g. SLOW PARSE from parser recovery and
# tutorial initialisation) belong on stderr; json_guard below fails loudly
# if any stdout line is not a JSON object.
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
: "${CLI_JS:?set by dune}"
: "${POLYFILL:?set by dune}"

json_guard() {
  python3 -c '
import json, sys
for i, line in enumerate(sys.stdin, 1):
    text = line.rstrip("\n")
    try:
        row = json.loads(text)
    except json.JSONDecodeError:
        print("headless-session: non-JSON line %d on stdout: %r" % (i, text),
              file=sys.stderr)
        sys.exit(1)
    if not isinstance(row, dict):
        print("headless-session: line %d is not a JSON object: %r" % (i, text),
              file=sys.stderr)
        sys.exit(1)
    print(text)
'
}

session() {
  # Backstop: if evaluation ever runs away (e.g. the step bound is
  # removed), the run fails here within a bounded time instead of
  # hanging the build.  Falls back to no limit when timeout is absent,
  # like the ./hazel launcher.
  if command -v timeout >/dev/null 2>&1; then
    timeout 90 node -r "$POLYFILL" "$CLI_JS" headless-session "$1" "$2" | json_guard
  else
    node -r "$POLYFILL" "$CLI_JS" headless-session "$1" "$2" | json_guard
  fi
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

echo "== case 6: a nested hole is open by its structural path, fillable by update_definition =="
session "$DIR/room_nested.hz" "$DIR/nested_fill.ndjson"

echo "== case 7: a malformed JSON line is refused and the session continues =="
session "$DIR/room.hz" "$DIR/malformed.ndjson"

echo "== case 8: a source needing parser recovery yields one JSON row, clean stdout =="
session "$DIR/room_paren.hz" "$DIR/look.ndjson"

echo "== case 9: an operator hole is preserved in the printed program =="
session "$DIR/room_operator.hz" "$DIR/look.ndjson"

echo "== case 10: two named let holes on one line are both listed =="
session "$DIR/room_two.hz" "$DIR/look.ndjson"

echo "== case 11: a hole marker inside a string literal is not an open hole =="
session "$DIR/room_string.hz" "$DIR/look.ndjson"

echo "== case 12: a hole marker inside a comment is not an open hole =="
session "$DIR/room_comment.hz" "$DIR/look.ndjson"

echo "== case 13: stdin is answered line by line (streaming) =="
python3 "$DIR/stream_test.py" "$CLI_JS" "$POLYFILL"

echo "== case 14: a non-terminating program is bounded, the session continues =="
session "$DIR/room_loop.hz" "$DIR/loop.ndjson"

echo "== case 15: insert_before/insert_after without a path are refused with invalid_tool_call =="
session "$DIR/room.hz" "$DIR/insert.ndjson"

echo "== case 16: a non-positive HAZEL_SESSION_STEP_LIMIT falls back to the default budget =="
HAZEL_SESSION_STEP_LIMIT=0 session "$DIR/room.hz" "$DIR/look.ndjson"
HAZEL_SESSION_STEP_LIMIT=-1 session "$DIR/room.hz" "$DIR/look.ndjson"

echo "== case 17: shadowed let holes are listed by occurrence-qualified paths, each fillable =="
session "$DIR/room_shadow.hz" "$DIR/shadow_fill.ndjson"

echo "== case 18: a shadowed name with only the inner binding open lists its occurrence path =="
session "$DIR/room_shadow_inner.hz" "$DIR/shadow_inner_fill.ndjson"

echo "== case 19: an explicit ? hole counts as open =="
session "$DIR/room_qhole.hz" "$DIR/look.ndjson"

echo "== case 20: a named let whose right-hand side is an explicit ? hole =="
session "$DIR/room_qlet.hz" "$DIR/look.ndjson"

echo "== case 21: a question mark inside a string literal is not an open hole =="
session "$DIR/room_qstring.hz" "$DIR/look.ndjson"
