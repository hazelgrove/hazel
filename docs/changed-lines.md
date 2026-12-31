# Which changes would pass the quick tests?

With Steve and [Hazel's build dependencies](../README.md#building-hazel),
run this in a trusted checkout on a PR branch (or use the merge's first
parent and merge commit). The tool uses the active opam switch.

```sh
steve build --cpu 4 --mem 6 -- scripts/changed_lines.py \
  --base origin/dev --head HEAD --cap 16 --seed 42 --json review.json
```

The script fetches Mutaml 0.4 and its dependencies with `opam source` in a
temporary clone. It samples edits inside changed `src/` Reason and OCaml
implementations, rotating between files and hunks. Use `--only src/path/File.re`
to narrow the review. Each edit runs against the passing quick
cases that reached it, after those cases pass again without the edit.

A survivor needs a passing replay in which at least one case hit the edit.
Activation at startup alone counts as `not_reached` if the replay passes.
Read survivors as prompts for tests. The report separates untried edits
(including startup-only code), startup failures, timeouts (10× control
time) and abnormal exits after activation (`aborted`, with `exit_code` in JSON).
Only a failed quick case counts as `noticed`.
Slow tests are excluded. Replacements use OCaml syntax. The JSON
includes the full list of covering suites and case numbers.

Files without a usable PPX list or mutation manifest appear under
`Not tried` and in `skipped_files` in the JSON. They do not use the edit cap.
