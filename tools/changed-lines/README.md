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
