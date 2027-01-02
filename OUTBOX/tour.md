# Share links with a leading `n` byte-length parameter

Try these three links on the same saved workspace:
- `?n=6&name=Example&share=18%253AInt` opens a scratchpad named `Example` containing `18:Int`, saves it to IndexedDB, and then clears `n`, `name`, and `share` from the URL.
- `?n=6&name=Example&share=18%253AIn` (one character cut off the end) alerts `"This share link is incomplete."`, removes `n`, `name`, and `share`, and leaves the saved mode and scratchpads untouched.
- `?share=18:Int` and `?share=3:Int` (no `n`) open `18:Int` and `3:Int` verbatim, exactly as on `dev`.

The property tests verify four laws: every link written by Encode Scratchpad in URL opens its exact program and reuses an identical scratchpad; cutting any suffix off such a link down to `n=` never opens a different program; any link without `n` opens arbitrary text as on `dev`; and a truncated link at startup preserves saved scratchpads and unrelated URL fields. The unit and property tests run against a fake window and fake IndexedDB, leaving `Main`'s real startup hook to `test/share_browser.js` in Chromium.

## From writing a link to clearing it

1. **Writing the link (`ScratchMode.write_share`, `ScratchMode.Update.encode_scratch_slide`)**: Clicking **Encode Scratchpad in URL** formats the current code scratchpad with `write_share(~name, ~text)` into `n=<utf8-bytes>&name=<encoded>&share=<encoded>` — with `n` first and no prefix inside `share`. `JsUtil.QueryParams.push_params` strips any existing `n`, `name`, and `share` fields and prepends the new query string in a single `history.pushState` without rewriting unrelated query parameters or the fragment. On a derivation slide, `share_query` returns `None`, so `push_params` removes all three share fields.

2. **Reading the query (`ScratchMode.read_share_query`, `ScratchMode.read_share`)**: On load, `read_share` passes `JsUtil.QueryParams.query()` into the single pure parser `read_share_query`, which returns `No_link | Incomplete | Program({ name, text })`. It splits raw `&` fields without dropping bare keys, validates `share` with `Stdlib.String.is_valid_utf_8` before `StringUtil.decompress` (so cut UTF-8 bytes cannot become U+FFFD), and validates `name` with `is_valid_utf_8` before falling back to `"Unknown Share"`. When `n` is present, `share` must decode to text whose UTF-8 byte length matches `n` exactly (`String.equal(expected, Int.to_string(String.length(text)))`); when `n` is absent, any decodable `share` opens as on `dev`.

3. **Startup and clearing (`Editors.Store.load`, `Editors.Store.link_followed`, `HazelDB.when_all_saved`)**: `Editors.Store.load` dispatches on `ScratchMode.read_share()`. On `Program`, it imports the scratchpad in Scratch mode and leaves the link in the URL until `Main` calls `link_followed`, which saves the model and waits for `HazelDB.when_all_saved` before removing `n`, `name`, and `share` (and leaves the URL alone if a write failed or a newer share link replaced it). On `Incomplete`, `load` removes `n`, `name`, and `share`, alerts `"This share link is incomplete."`, and loads the user's saved mode (`load_saved`).

## The tests

`test/Test_ExportAll.re` uses the same `ScratchMode.write_share` and `ScratchMode.read_share_query` functions as production code. Its four QCheck properties cover round-trip encoding, arbitrary suffix cuts down to `n=` (both double-escaped and single-escaped), dev-compatible links without `n` over arbitrary strings including `<len>:<text>` shapes, and startup isolation with unrelated URL parameters. Fixed tests check `18:Int` and `3:Int` with and without `n`, invalid `n` values, cut UTF-8 in `share` and `name`, Tutorial-mode preservation, derivation slides removing `n`/`name`/`share`, failed IndexedDB writes, and newer links superseding a pending clear. `test/Test_HazelDB.re` provides the deterministic deferred IndexedDB harness (`with_database`), and `test/share_browser.js` exercises `Main`'s startup path on `?n=3&name=Example&share=999` in Chromium.

## The changed files <!-- changetour:files -->

### Query parsing and share-link format

- `src/util/JsUtil.re`, `src/util/JsUtil.rei`: Replaces per-parameter `Url.Current` helpers with raw `QueryParams.query`, `remove_params`, and `push_params` so share fields can be prepended or cleared without disturbing unrelated parameters or fragments.
- `src/web/view/ScratchMode.re`, `src/web/view/ScratchMode.rei`: Defines `share_link` (`No_link | Incomplete | Program`), `share_fields` (`["n", "name", "share"]`), `write_share`, `read_share_query`, and `Update.share_query`, removing the old `N:` prefix from `share`.
- `src/web/app/editors/Editors.re`: Switches startup loading and `link_followed` to `ScratchMode.read_share()`, clearing `n`, `name`, and `share` on incomplete links or after `HazelDB.when_all_saved` commits the imported scratchpad.
- `src/web/HazelDB.re`, `src/web/HazelDB.rei`: Adds `when_all_saved` (and exposes `waiting` for test resets) so callers can wait until every queued IndexedDB write has committed.

### Tests

- `test/Test_ExportAll.re`: Replaces the old prefix-based share tests with the three new share-link laws, the startup truncation law, the `18:Int`/`3:Int` fixed examples, and updated startup/reload/UTF-8/derivation tests for `?n=...&name=...&share=...`.
- `test/Test_HazelDB.re`: Resets `HazelDB.waiting` in `fresh` and adds `with_database` to defer and selectively fail IndexedDB transactions in tests.
- `test/share_browser.js`: Exercises `Main`'s startup import, URL clearing, and reload in Chromium with `?n=3&name=Example&share=999`.

### Review notes

- `OUTBOX/description.md`: Proposed pull request description stating the user-visible behavior, three rules, `Fixes #3668`, and tests.
- `OUTBOX/tour.md`: Guided walkthrough of the new share-link format, startup persistence, and test suite.
- `OUTBOX/report.md`: Implementation summary, design choices, verification outputs, mutation checks, and what was not run.
