#!/bin/sh
# Check that every library, executable and test stanza in the given dune files
# (by default every dune file under src/ and test/) preprocesses with
# ppx_fuse_fun. Run by `make ci-check`.
#
# Without it a stanza still builds and passes its tests: Reason >= 3.16 parses
# `(a, b) => e` as two nested one-argument functions (reasonml/reason#2949),
# and a self tail call through such a function only overflows the stack under
# js_of_ocaml, and only once the recursion is deep enough (see
# src/ppx_fuse_fun/dune). So forgetting it has to be caught here.
#
# Not checked: src/ppx_fuse_fun itself (the rewriter, in OCaml) and bench/,
# whose dune file perf-compare.sh copies into base checkouts that may predate
# the ppx.
set -eu

cd "$(dirname "$0")/.."

if [ "$#" -eq 0 ]; then
  # An assignment, not `set -- $(...)`, so that set -e sees git fail.
  files="$(git ls-files -- 'src/dune' 'src/**/dune' 'test/dune' 'test/**/dune' \
    ':(exclude)src/ppx_fuse_fun/')"
  set -- $files
fi
# With no files awk would read stdin and pass without checking anything.
if [ "$#" -eq 0 ]; then
  echo "error: no dune files to check" >&2
  exit 1
fi

# Reads each file as s-expressions: `;` comments and strings are skipped, and a
# stanza is a top-level list. Prints FILE:LINE: (HEAD NAME) for each offending
# stanza; NAME is its (name ...) or (names ...) field, if it has one.
awk '
  function report() {
    if (head ~ /^(library|executable|executables|test|tests)$/ && !fused) {
      printf "%s:%d: (%s%s) does not list ppx_fuse_fun in its (preprocess (pps ...))\n",
        FILENAME, start, head, (name == "" ? "" : " " name)
      bad = 1
    }
  }
  FNR == 1 { depth = 0; in_string = 0 }
  {
    line = $0
    n = length(line)
    i = 1
    while (i <= n) {
      c = substr(line, i, 1)
      if (in_string) {
        if (c == "\\") { str = str substr(line, i, 2); i++ }
        else if (c == "\"") {
          in_string = 0
          # A quoted (name "x").
          if (want == "name" && depth == 2 && name == "") { name = "\"" str "\""; want = "" }
        }
        else str = str c
        i++
        continue
      }
      if (c == ";") break
      if (c == "\"") { in_string = 1; str = ""; i++; continue }
      if (c == "(") {
        depth++
        if (depth == 1) { start = FNR; head = ""; name = ""; fused = 0; want = "head" }
        else if (depth == 2) want = "field"
        i++
        continue
      }
      if (c == ")") {
        depth--
        if (depth == 0) report()
        i++
        continue
      }
      if (c ~ /[ \t]/) { i++; continue }
      # An atom.
      j = i
      while (j <= n && substr(line, j, 1) !~ /[ \t();"]/) j++
      atom = substr(line, i, j - i)
      if (atom == "ppx_fuse_fun" && depth >= 3) fused = 1
      if (want == "head" && depth == 1) head = atom
      else if (want == "field" && depth == 2 && (atom == "name" || atom == "names")) want = "name"
      else if (want == "name" && depth == 2 && name == "") name = atom
      if (want != "name" || name != "") want = ""
      i = j
    }
  }
  END { exit bad }
' "$@"
