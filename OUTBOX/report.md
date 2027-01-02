# Report: Share links with a leading `n` byte-length parameter (#4016)

## What changed

1. **Merged `origin/dev` (`f1ca050570`)** into `finish/4016-length` (no rebase).
2. **Share-link format (`src/web/view/ScratchMode.re`, `src/web/view/ScratchMode.rei`)**:
   - Replaced the old `N:PROGRAM` prefix inside `share` with a leading `n` query parameter carrying the program's UTF-8 byte length: `?n=<bytes>&name=<encoded>&share=<encoded>`. No fallback for the branch's old `share=18:...` prefix remains.
   - Added one small writer `write_share(~name, ~text)` and one small parser `read_share_query(query)` returning `No_link | Incomplete | Program({ name, text })`, plus `share_fields = ["n", "name", "share"]` and `Update.share_query`. Both production code and tests use these directly.
   - Rules implemented in `read_share_query`:
     - When `n` is present (including bare `n`): `share` must be present with a value, valid UTF-8 (`Stdlib.String.is_valid_utf_8`), decodable via `StringUtil.decompress`, and its decoded UTF-8 byte length must match `n` canonically (`String.equal(expected, Int.to_string(String.length(text)))`). Otherwise returns `Incomplete`.
     - When `n` is absent: if `share` is absent returns `No_link`; if `share` is present and valid UTF-8 + decodable, opens the program verbatim as on `dev` (including `18:Int` and `3:Int`); if `share` is bare or unreadable, returns `Incomplete`.
     - Invalid UTF-8 in `name` still falls back to `"Unknown Share"` before storage-key collision checks.
3. **Query-string handling (`src/util/JsUtil.re`, `src/util/JsUtil.rei`)**:
   - Replaced `get_arguments`, `set_arguments`, `get_param`, `set_param`, and `has_param` with `query`, `remove_params`, and `push_params`, backed by one shared `update_query` helper (net -46 lines in `JsUtil.re`).
   - `encode_scratch_slide` now writes `?n=...&name=...&share=...` (or clears all three on a derivation slide) in a single `history.pushState`, preserving unrelated query parameters (including bare flags and raw escapes) and `#fragment`, and handling sandboxed frames.
4. **Startup & clearing (`src/web/app/editors/Editors.re`)**:
   - Removed `has_share` and local `share_fields`; `load` and `link_followed` now dispatch directly on `ScratchMode.read_share()`.
   - `clear_share` now removes `["n", "name", "share"]`.
   - Preserved all other branch behavior: keeping the link until `HazelDB.when_all_saved` commits, preserving a newer link created before the save settles, alerting `"This share link is incomplete."` on `Incomplete`, and keeping the saved editor mode (including Tutorial).
5. **Tests (`test/Test_ExportAll.re`, `test/share_browser.js`)**:
   - Replaced the old prefix-based laws with the three requested share-link laws plus the startup truncation law:
     - `encoded_link_opens_its_program` (`~quick=6, ~count=200`): every link written by Encode Scratchpad in URL starts with `n=`, opens its exact text (with fuzzed whitespace, trailing newlines, and nested manual probes), and reopens an identical scratchpad without copying.
     - `cut_never_opens_other_program` (`~quick=8, ~count=200`): cutting any suffix off an encoded link (double- or single-escaped) leaving at least `n=` never opens another program (refused as `Incomplete`, or opens the exact same program when only an empty suffix was cut).
     - `link_without_n_opens_any_text` (`~quick=20, ~count=200`): a link without `n` (with or without `name`) behaves as on `dev` for any text.
     - Startup truncation law (`~quick=2, ~count=50`): any strict cut leaving at least `n=` alerts once, clears the link, keeps the saved scratchpad and unrelated URL fields/fragment, and stays clean across reloads.
   - Added fixed unit tests for `18:Int` and `3:Int` (each with and without `n`, plus wrong `n`, through both `read_share_query` and `Editors.Store.load`).
   - Updated all existing share unit tests (`share_params_need_text`, `reload_share`, `failed_save_keeps_link`, `new_link_is_kept`, `share_utf8`, `truncated_name`, `rejected_in_tutorial`, `malformed_share`, `complete_share`, `truncated_share`) and `test/share_browser.js` to `?n=...&name=...&share=...`.

## Reuse and structure decisions

- **Query reading/writing**: Previously split across `JsUtil.QueryParams.get_param`/`has_param`/`set_param`, `ScratchMode.decode_share`/`read_share`/`share_params`, `Editors.Store.has_share`/`share_fields`, and a duplicated `share_query` helper in `Test_ExportAll.re`. Consolidating into `ScratchMode.write_share` + `ScratchMode.read_share_query` (42 lines) and `JsUtil.QueryParams.update_query` (40 lines) removed the duplication and eliminated `get_arguments`, `set_arguments`, `get_param`, `set_param`, `has_param`, and `has_share`.
- **Generators and test helpers (> ~30 lines)**:
  - `arbitrary_text` (~28 lines in `test/Test_ExportAll.re`): composes `QCheck.Gen.string_printable` and `Test_MenhirFuzz.arb_fuzzed.gen` (`test/Test_MenhirFuzz.re`), listing by hand only URL/colon edge tokens (`:`, `%`, `&`, `=`, `+`, `#`, space, newline, `λ`, `中`, `18:Int`, `3:Int`) and `<len>:<text>` shapes that neither existing generator reliably produces.
  - `colon_programs` (~50 lines): dedicated fixed test for the required `18:Int` and `3:Int` cases across encoded, single-escaped, raw, dev-encoded, wrong-`n`, and full `Editors.Store.load` paths.
  - `share_params_need_text` (~45 lines): extends the existing test at the same location in `test/Test_ExportAll.re` to call `ScratchMode.Update.encode_scratch_slide` directly and verify exact URL output on Code and Drv slides.

## What was tried and observed

- **Static checks**:
  - `bash scripts/check-interfaces.sh`: passed (15 allowlisted).
  - `bash scripts/test-check-interfaces.sh`: passed.
  - `python3 scripts/test_find_dead_code.py`: passed (12/12).
  - `node --test .github/scripts/plan-checks.test.js`: passed (117/117).
  - `bash .github/scripts/test-write-coverage-report.sh`: passed.
  - `python3 scripts/check_test_clocks.py`: passed.
  - `dune build @src/fmt @test/fmt --profile dev`: passed.
  - `make ci-check` (`scripts/check_ppx_fuse_fun.sh` + `dune build @check --profile release`): passed with zero warnings.
- **Targeted & extended property runs**:
  - `bash test/run_node.sh test ExportAll -q`: 23 tests passed in 2.776 s.
  - `bash test/run_node.sh test ExportAll`: 43 tests passed in 8.954 s (200 + 200 + 200 + 50 law cases).
  - `QCHECK_LONG=1 QCHECK_LONG_FACTOR=5` in parallel across seeds `42`, `101`, `2027`, and `9999`: all 4 passed (4,000 cases each for the three main laws, 1,000 cases for the startup law; 22.9–28.9 s per seed).
  - `bash test/run_node.sh test HazelDB`: 26 tests passed in 2.034 s.
- **Quick-suite time impact**:
  - Running only the 14 quick share tests (`ExportAll 0..32 -q`) took 1.844 s wall time vs 1.452 s for a single quick test (`ExportAll 14 -q`), so all share tests combined add ~0.4 s to the quick suite (and the new Law 3 adds < 0.05 s).
- **Mutation checks showing the laws catch the bugs**:
  - Switching off the `n` byte-length check in `ScratchMode.read_share_query` (dev behavior) failed `cutting a share link past n= never opens another program` (`ExportAll 8`) on `QCHECK_SEED=42` (shrunk after 12 steps, cut at 25 bytes).
  - Rejecting links without `n` (old #4016 behavior) failed `a link without n behaves as on dev for any text` (`ExportAll 14`) on `QCHECK_SEED=42` (shrunk after 9 steps to `(false, "")`).
  - Both temporary patches were reversed with `git apply -R`.
- **Full quick suite, performance budgets, and dead-code check**:
  - `HAZEL_TEST_SHARDS=4 make ci-test-quick`: passed (`15646 tests: 0 failed, 4 skipped`).
  - `make ci-test-perf`: passed (39 performance-budget tests in 94.640 s, all incremental cache consistency checks passed, and `Scaling check: 78 families within limits`).
  - `dune build @ocaml-index --profile dev` + `python3 scripts/find_dead_code.py --no-build`: zero dead or test-only definitions in `JsUtil`, `ScratchMode`, `Editors`, or `HazelDB`.

## What was not tried / what is left

- `test/share_browser.js` was updated to `?n=3&name=Example&share=999`, but not executed in Chromium here because `playwright-core` is not installed in this environment and outbound network access is restricted.
- `gh pr view 4016` could not be run (`gh` is unauthenticated and outbound network access is restricted), so the two closing lines of `OUTBOX/description.md` could not be copied verbatim from the current GitHub PR description; replace those two closing lines with the present PR's closing lines if they carry specific metadata.
- The full test suite (`@runtest`) was not run, per project instructions (left to the coordinator/merge queue on the final head).
