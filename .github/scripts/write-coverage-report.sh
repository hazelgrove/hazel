#!/usr/bin/env bash
# Writes bisect_ppx's line-by-line report to the given file as Coveralls JSON,
# with the measured commit as `git.head.id`.
#
# Not `bisect-ppx-report coveralls --git`: that also writes the commit's
# subject and author, escaped as OCaml strings, so a non-ASCII one makes a file
# that is not JSON.
set -euo pipefail

out=$1
bisect-ppx-report coveralls "$out"
node -e '
  const fs = require("fs");
  const [out, id] = process.argv.slice(1);
  const report = JSON.parse(fs.readFileSync(out, "utf8"));
  fs.writeFileSync(out, JSON.stringify({ git: { head: { id } }, ...report }));
' "$out" "$(git rev-parse HEAD)"
