# Which changes would pass the quick tests?

From a trusted checkout with Steve, Node, npm and the `hazel-js-upgrade` switch,
run this on a PR branch (or use the merge's first parent and merge commit).

```sh
steve build --cpu 4 --mem 6 -- scripts/changed_lines.py \
  --base origin/dev --head HEAD --cap 16 --seed 42 --json review.json
```

The script fetches Mutaml 0.4 and its dependencies with `opam source` in a
temporary clone. It samples edits inside changed `src/` Reason and OCaml
implementations, rotating between files and hunks. Use `--only src/path/File.re`
to narrow the review. Each edit runs against the quick cases that reached it.
Read survivors as prompts for tests. Unreached edits are separate and can
include startup code. Slow tests are excluded. Replacements use OCaml syntax.
