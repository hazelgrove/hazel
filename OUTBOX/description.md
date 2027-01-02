🤖 Updated share links so the expected byte length travels in its own leading `n` query parameter instead of inside `share`.

Opening a truncated share link no longer imports a partial program or silently truncates a user's code: Hazel refuses the link with `"This share link is incomplete."`, removes the share parameters, and leaves the user's saved editor mode, scratchpads, and unrelated URL parameters untouched. Existing links without `n` — including programs containing `:` such as `18:Int` and `3:Int` — continue to open verbatim as on `dev`.

### Rules

1. **Encode Scratchpad in URL** writes `?n=18&name=...&share=PROGRAM` (before any unrelated query fields). `n` is the UTF-8 byte length of the program and comes first so that cutting the end of the URL cannot drop `n` while leaving a truncated `share`. The program stands in `share` as-is, with no length prefix.
2. **When `n` is present**: if `share` is present, valid UTF-8, valid URL-encoded text, and its decoded UTF-8 byte length matches `n`, the program opens. Otherwise (`share` is missing or bare, the decoded length differs, `share` has invalid UTF-8 or escapes, or `n` is missing a value or is not a canonical non-negative integer), Hazel alerts `"This share link is incomplete."`, clears `n`, `name`, and `share`, and loads the user's saved mode without modifying any scratchpad.
3. **When `n` is absent**: the link opens exactly as on `dev` for any text (`18:Int` and `3:Int` included). Unreadable `share` values (bare `share`, invalid UTF-8, or invalid percent-escapes) are treated as incomplete.

Beside this, a readable share link stays in the address bar until IndexedDB commits the imported scratchpad (`HazelDB.when_all_saved`); if the write fails or a newer share link is written before the save settles, the address is kept. A derivation slide clears `n`, `name`, and `share`, and invalid UTF-8 in `name` falls back to `"Unknown Share"` before checking storage keys.

Fixes #3668

### Testing

Property tests in `test/Test_ExportAll.re` check four laws:
- **Encoded round-trip**: every link that Encode Scratchpad in URL writes (`?n=...&name=...&share=...`) opens its exact program (including fuzzed whitespace, trailing newlines, and nested manual probes) and reopens an existing identical scratchpad without making a copy.
- **Truncation safety**: cutting any suffix off an encoded link (double-escaped or single-escaped) that leaves at least `n=` never opens another program — it is refused as `Incomplete`, or opens the exact same program when only an empty suffix was cut.
- **Dev compatibility without `n`**: any link without `n` (with or without `name`) opens arbitrary text verbatim, including strings shaped like `<len>:<text>`, Unicode, punctuation, and fuzzed Hazel expressions.
- **Startup isolation**: any strict cut of an encoded link past `n=` alerts `"This share link is incomplete."`, removes the share parameters, preserves the saved scratchpad and unrelated URL fields/fragment, and stays clean across reloads.

What the properties leave out: `Main`'s real startup action in a live browser is not exercised by the unit tests; `test/share_browser.js` exercises that path in Chromium (opening `?n=3&name=Example&share=999`, waiting for URL cleanup after IndexedDB commit, and reloading).

Fixed unit tests cover `18:Int` and `3:Int` (each with and without `n`, plus wrong `n`), empty/Unicode/colon links, invalid `n` forms, invalid UTF-8 in `share` and `name`, preserving Tutorial mode on rejection, derivation slides clearing `n`/`name`/`share`, failed IndexedDB writes keeping the link, and newer share links surviving an earlier save settling.

---
Generated with assistance from an AI agent.
Reviewed and verified against Hazel's static checks, quick suite, performance budgets, and extended QCheck seeds.
