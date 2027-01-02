🤖 Co-authored with Andrew Blinn (disconcision).

Hazel saves the slide you edit about a second after a key. Until now it wrote the whole program each time, and a second copy of it as text. In a long slide this stopped typing for a moment.

Now each top-level definition is saved by itself (a module counts as one), and only a changed definition is written again. A save without a change writes nothing. This is how the slide `Demo` with `let x = 1 in x + 1` is stored, with short ids:

| Key | Contents |
|---|---|
| `scratch:_meta` | the slides in order, here `s` with the name `Demo`, and which one is open |
| `scratch:s` | the ids `a`, `b` in order, the caret, the selection and other state of the editor |
| `item:a` | `let x = 1 in`, as pieces and as text |
| `item:b` | `x + 1`, as pieces and as text |
| `scratch:s:agent` | the conversation with the assistant |

One digit typed in a slide of 4,000 lines, in Chromium, #3542 → here (medians of seven runs):

| Line | Time of the save (ms) | Bytes written | Opening the slide (ms) |
|---:|---:|---:|---:|
| 1 | 173 → 23 | 3,845,133 → 149,098 | 441 → 336 |
| 2,001 | 163 → 20 | 3,845,133 → 149,487 | 428 → 363 |
| 4,000 | 162 → 20 | 3,845,116 → 148,979 | 412 → 354 |

Most of what is still written is the list of ids. The database takes 7% more space.

**When the page closes in the middle of a save**, each slide is saved in one database transaction, so it is always one tab's complete state, never a mixture. What was not saved yet is kept in `localStorage` with the slide's version stamp and replayed at the next start: if the slide has the same stamp in the database, it is saved in place; if another tab saved that slide in the meantime, the closing tab's version is not merged or dropped — it is kept as a slide of its own with the next free name and its own copied definitions. Each `localStorage` entry is removed only after its transaction succeeds, and reading the same entry from two tabs creates at most one recovered slide. If the browser refuses both IndexedDB and `localStorage`, the changes since the last save can be lost; Hazel says so, unless the browser is just closing the page. One save that the browser refuses does not hold up the others.

**With two tabs open**, each slide carries a version stamp of the tab and save number that last wrote it, and each tab remembers the stamp it last read or wrote. When both tabs edit the same slide (whether the program or the assistant conversation), the last live save wins and writes the whole slide in one transaction, so the stored slide is never a mixture of two tabs. The list of slides keeps slides added by another tab; if both add a slide of the same name, the second gets the next free name and its tab shows it from the next save on. A slide that the other tab deleted comes back if you edit it, not if you only look at it.

**If a definition cannot be read**, its text is read instead, and if that fails too, a hole is shown in its place. An unreadable result of the stepper costs only that result. If the record of a whole slide cannot be read, it is kept, also when you edit the slide.

**Slides saved before this change open empty.** To keep one, export it before and import it after. Exported files and share links are the same as before.

**Look first at** `ItemPersist.re` (a program and its definitions), then `SlideStore.re` (slides, per-slide transaction planning, and conflict recovery) and `HazelDB.re` (version stamps, single-transaction writes, and unload recovery). `Test_SlideTabs.re` has laws with random edits, undos, switches, new, renamed and deleted slides, failed saves, hides, mid-save closes and restarts across two or three tabs.

**Stands on** #3542.

**Not covered.** Exercises and tutorials are saved as before. Only Chromium was tried.

Fixes #3554.

🤖 Generated with [Claude Code](https://claude.ai/code)

https://claude.ai/code/session_01Cm3Bai9SzduKo8HZXjjCXk
