#!/usr/bin/env bash
# Writes bisect_ppx's line-by-line report to the given file as Coveralls JSON,
# with the measured commit as `git.head.id`. On failure, writes no file.
#
# Not `bisect-ppx-report coveralls --git`: that also writes the commit's
# subject and author, escaped as OCaml strings, so a non-ASCII one makes a file
# that is not JSON.
set -euo pipefail

out=$1
# Its own statement: `set -e` ignores a failing $(...) inside an argument.
id=$(git rev-parse HEAD)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
bisect-ppx-report coveralls "$tmp/raw.json"
node -e '
  const fs = require("fs");
  const [raw, complete, id] = process.argv.slice(1);
  const report = JSON.parse(fs.readFileSync(raw, "utf8"));
  fs.writeFileSync(complete, JSON.stringify({ git: { head: { id } }, ...report }));
' "$tmp/raw.json" "$tmp/report.json" "$id"
mv "$tmp/report.json" "$out"
