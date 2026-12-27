# Changed lines

A manual review experiment for Hazel. Run from a trusted clone with the PR
refs already fetched, Steve, Node, npm and the hazel-js-upgrade switch.

```
tools/changed-lines/changed_lines.py --base origin/dev --head HEAD \
  --cap 60 --seed 42 --json "$TMPDIR/review.json"
```

Use `--only src/path/File.re src/other.ml` for a smaller review. Paths are
relative to the repo root. Counts use new-side lines containing source tokens
since the merge base, excluding interfaces and Linguist-generated files.
The cap applies to edits. Sampling rotates between files and, within each
file, between hunks, with seeded shuffling to break ties.

In a shared-object clone under `$TMPDIR`, the script fetches Mutaml 0.4 and
two dependencies with `opam source`. Nothing is installed. It extends Mutaml
with comparison negation, narrows omission spans, and keeps only whole edits
inside a single new-side hunk. It builds the JS test program once. The
replacement in a displayed line uses OCaml notation even in Reason files.

The two quick shards record which mutation guards each passing case evaluated.
Each distinct list of covering cases runs unmutated in increasing CPU time
order, then in a fresh process per edit with Alcotest bail and ten times that
control's wall time. QCheck stays at 42. Two Node workers fit the 6 GB limit.
Build CPU includes setup and compilation. Run CPU includes discovery and
controls. Hangs count as noticed. Unreached edits cost no mutant run.

This measures exercised guards inside quick cases. It misses module setup,
other tests and edits outside the operator set. A survivor needs review.
Some heads, unusual Dune layouts, or pattern merges across GADT branches
can fail to build. Failures of the harness or controls abort the review.

An edit reached during a test can also run at module initialization. A fatal
OCaml exception during startup counts as noticed only with a matching
activation record. It is identified separately in JSON by `startup_exception`.
