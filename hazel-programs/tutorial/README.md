# Tutorial-mode slides (authored from text)

These `.hzt` text files ARE the **Tutorial-mode** lessons (the gated,
prompt-panel UI): they are embedded at compile time (ppx_blob, like the
documentation slides) and parsed into `Tutorial.spec` records, each when first used.
There is also an inverse (`tutorial-decode`) that turns compiled lessons
back into this text format, and a verifier (`tutorial-verify`).

## The iteration loop

```bash
# 1. Edit .hzt files in this directory.
# 2. Rebuild and run the app:
make dev
```

Slide order is the order of the list in `src/tutorialslides/Slides.re`
(filename sort by convention). **Adding, removing, or renaming a slide**
means updating that list too — one `[%blob]` line per file.

Two lesson sets share this directory, told apart by the folder in each
lesson's `@title` (see below) rather than by where the file sits: the
numbered `NN-name.hzt` onboarding lessons (`Basics`, `Tuple Structural
Operations`, `Tables`), and the unnumbered probes tutorial (`Probes`),
whose filenames carry no order of their own — the `Slides.re` list is it.
Keep a folder's lessons adjacent in that list; prev/next walks one folder.

Renaming a probes lesson also changes its `module_name`, which keys the
per-slide config table (`TutorialProbeConfig`) — update
that key in the same pass.

## File format

The `.hzt` extension marks this format: prose plus marker sections, NOT a
Hazel program (a `.hz` file anywhere in the repo must parse, and these do
not).

In instructor mode, **Export Lesson (.hzt)** downloads the current
lesson under its original filename. The file includes the current edits,
tests and any solution. Export preserves probe triggers but can lose manual
display settings such as turning off rich display.
Review the file before sharing it with students.
To load the edited lesson, replace its source file and rebuild.
**Export Submission** still saves a submission as JSON.

Start each marker at column zero and use it only once. An indented `@`
is always content. For example, both `  @hint` and `  @@hint` in a prompt
appear exactly as written. Double a literal `@` only at column zero,
including in Hazel code. Write `@@test` to display `@test` at the start
of a line.

One blank line before the next marker separates sections. Additional blank
lines are content. Each flag can appear once and versions are nonnegative
integers.

| marker | maps to | notes |
|---|---|---|
| `@title` | `title` | the lesson name; defaults to one derived from the filename |
| `@prompt` | `prompt` | markdown for the instructions panel |
| `@code` | `your_impl` | editor contents (parsed with `MarkerParse.of_text`) |
| `@test` | `hidden_tests.tests` | defaults to `test true end` when absent or blank |
| `@solution` | `solution` | optional; a `@code` replacement that must pass every `@test` (checked by `Test_Tutorial`), hidden in the student editor but included in lesson exports |
| `@hint` | `display_hint` | short one-liner |
| `@reference` | `task_reference` | markdown for the Task Reference sidebar |
| `@hints` | `hidden_tests.hints` | one hint per line |
| `@flags` | misc | space-separated: `wrapper`, `show_report`, `version=N`, `id=<uuid>` |

- **No markers** → the whole file is `@code`.
- Holes are `¿` — the editor's implicit Grout, and what you are asking the
  student to fill. Probes and projectors round-trip as `^^probe(...)`.
  - In *expression* position `?` is an explicit hole *tile*, which the student
    deletes rather than fills. It is not the same thing — prefer `¿`.
  - In *type* position `?` means the unknown type (as in lesson 22), which is
    neither of the above.
  - `⧖` is an operator hole, a missing operator between two operands
    (`1 ⧖ 2`). The editor writes it when a program has one; a lesson has
    no reason to.
- `wrapper` binds the **whole** `@code` as `answer` — `let answer = <impl> in
  <tests>` — so the tests see `answer` and nothing else the impl defined. Use
  it for "write one expression" lessons, where there is no binding to name.

  Without it the tests are appended *inside* the impl's own `let` chain
  (`EditorUtil.append_exp` recurses into `Let` bodies), so every binding the
  impl introduces is in scope for them. That is how a lesson whose tests
  reference `first_four` works — and it is why a lesson needing more than one
  name must leave `wrapper` off.

## Decoding lessons → text

```bash
./hazel tutorial-decode            # writes all compiled lessons to
                                   #   hazel-programs/tutorial-imported/
./hazel tutorial-decode "Holes"    # prints matching lessons to stdout
```

`tutorial-imported/` is a sibling dir (NOT under this one, and gitignored) so
its files are not compiled in until you deliberately move them here.

## Verifying

```bash
./hazel tutorial-verify            # per-slide OK/MISMATCH + summary
./hazel tutorial-verify --verbose  # also print before/after text for mismatches
```

`tutorial-verify` checks that each slide's impl/tests text is a **fixed point**
of the text round-trip (`to_text` == `to_text ∘ of_text ∘ to_text`). A clean
slide is reproduced faithfully by decode→encode (IDs aside).

`Test_TextRoundtrip.re`'s `TutorialLessons` group asserts the same property
over every shipped lesson, so the CLI is for *diagnosing* a mismatch
(`--verbose` prints before and after), not for catching one.

## Source pointers

`src/tutorialslides/Slides.re` (the embedded file list),
`src/hzt/TutorialSections.re` (the sections of a lesson's text),
`src/web/exercises/TutorialText.re` (lesson reader and writer),
`src/CLI/TutorialDecode.re` (CLI export and verification). The text round-trip
engine is `src/haz3lcore/zipper/MarkerParse.re` (`to_text` / `of_text`, and
the `¿`/`⧖` convention) over `src/haz3lcore/zipper/PersistentZipper.re`.

### A literal `@` at column zero

If a lesson continues `[1]` on the next line with `@ [2]`,
write the two lines as follows. The editor still shows a single `@`.

```
[1]
@@ [2]
```
