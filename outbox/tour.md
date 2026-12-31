# Following a token through a paste

Every old token still whole at its translated position keeps its ID and probe. Replacing a selection removes its characters. A genuine join changes the token, and delimiters of a single form have only one ID between them. The first delimiter present owns it. Undo takes IDs from the saved state.

Start in `Test_TypingOrder.pasted_ids` and `pasted_probes`. An old character goes to a known offset or disappears. A history in `Test_TypingJudge` names it by its original word and offset instead. Both use `tiles_by_place`. Try `fix ` before the `x` in `[x]`. While the reader is still at `fi`, the old name can already be part of a keyword. The last space separates the two again.

Follow `Paste` to `Perform.settle`. After the reader has decided what the tokens are, `Reassociate.preserve_ids` scans from the two ends. It reserves the IDs of survivors and replaces any stray uses at the same time. The probe on `x` still uses the original ID. No temporary edit state escapes this action.

A move gives two observations, one after cutting and one after pasting. In `1 ./x` cutting the space can make the editor retype even the final `x`. The same check inside `Settle.recut` has a simpler correspondence because all characters are still at their old offsets.

## The changed files <!-- changetour:files -->

### The law and the editor actions

- `test/Test_TypingOrder.re`: The editing oracle follows characters through a paste, including Copy and replacement, checks actual probe entries on survivors, and exercises keyword fragments, adjacent symbols, brackets and true joins.
- `test/Test_TypingJudge.re`: The history law checks single tokens alongside forms, including both actions of Move, with a cut through a numeric token boundary in its examples.
- `src/haz3lcore/zipper/action/Perform.re`: The common end of all paste paths restores IDs after settling and expanding triggers, before indentation.
- `src/haz3lcore/zipper/action/Settle.re`: Retyping a run after a cut restores IDs at unchanged positions too.

### Matching and assignment

- `src/haz3lcore/zipper/Reassociate.re`, `src/haz3lcore/zipper/Reassociate.rei`: The existing token cursor now also matches the two sides of a paste and builds a simultaneous ID assignment.
- `src/haz3lcore/tiles/Segment.re`, `src/haz3lcore/tiles/Segment.rei`: The shared ID traversal now supports partial renaming while retaining unchanged pieces and keeping projector syntax together.
- `src/haz3lcore/zipper/Parser.re`: The splice check skips splitting the clipboard into characters when neither side can join and uses the grapheme array directly elsewhere.

### Notes

- `outbox/rule.md`: The argument for matching from both ends includes the ownership rule for shared delimiters and joins.
- `outbox/answers.md`: The implementation choices, failure cases, test coverage and work counts record how the repair was checked.
- `outbox/title.txt`, `outbox/description.md`, `outbox/tour.md`: The proposed title, issue links and reading guide describe the change that takes over #3753.
