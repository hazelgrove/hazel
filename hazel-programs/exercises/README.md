# Writing an exercise

Each code or theorem exercise is one UTF-8 `.hzt` file in this directory.
Hazel embeds these files at build time and reads them the first time
something asks for exercises. Derivations still use OCaml modules.

## Try a code exercise

Save this as `double-it.hzt`. Generate a fresh UUID for each new exercise
with `python3 -c 'import uuid; print(uuid.uuid4())'`. Keep that ID through
edits and renames. It identifies the exercise in saved work and submissions.

```
@title
Double It

@flags
id=920b3312-3898-4a43-9ad3-41cd7cfc5447 required_tests=1 provided_tests=0

@points
test_validation=1 mutation_testing=1 impl_grading=2

@prompt
Write a function that doubles an integer.
@@test introduces the hidden tests in the exercise file.

@prelude
¿

@code
let twice = fun n -> ¿ in ¿

@your-tests
¿

@solution
let twice = fun n -> n + n in ¿

@bug adds one
let twice = fun n -> n + 1 in ¿

@test
test twice(3) == 6 end

@hints
try three
```

Add a line to `sources` in
`src/web/exercises/settings/ExerciseSettings_base.re` at the position
where the exercise should appear.

```reason
("double-it.hzt", [%blob "../../double-it.hzt"]),
```

Update that list for each addition, rename or removal. Run `make dev`
and then `make serve` from the repository root. Open
<http://localhost:8000>, choose **Exercises** and use the arrows to
reach **Double It**. To try for four points, enter `test twice(3) == 6 end`
in the test cell and `n + n` in the first implementation hole. The test
passes against the solution and catches the bug.

## File format

Write markers at column zero. For a literal line starting with `@` in
any body, double the first `@`. For example, `@@test` in a prompt
displays as `@test`, and `@@ [2]` in code reads as `@ [2]`.
An indented line needs no escape.

One empty line immediately before the next marker separates sections.
That separator is optional. Extra empty lines, including empty lines at
the end of the file, belong to the body. End the last line with a newline.
Keep indentation as you want it in the editor.

Sections can appear in any order. Only `@bug` and `@syntax` can repeat.
Their order within each group matters. Put each setting in its section
once, separated by spaces, tabs or line breaks. Counts and points are
nonnegative decimal integers and default to zero.

Both kinds need a nonempty **@title** and **@flags** with `id=<uuid>`.
Both allow a Markdown `@prompt` and a Hazel `@prelude`. The optional
`module=Name` flag overrides the name derived from the filename,
for example `Ex_DoubleIt` from `double-it.hzt`. It determines the export
filename.

### Code

Include **@code**, **@solution** and **@test**, even while drafting.
A section may have an empty body. Use `¿` for a hole and `⧖` for a
missing operator. The trailing `in ¿` in a prelude or implementation
leaves room for the next cell. Define the same names in the starter,
solution and bugs.

| Section | Contents |
|---|---|
| `@flags` | In addition to the shared flags, `required_tests=N` counts all required tests, including the `provided_tests=N` given in `@your-tests`. |
| `@points` | `test_validation=N mutation_testing=N impl_grading=N` |
| `@code` | Starting implementation |
| `@your-tests` | Starting tests |
| `@solution` | Correct implementation |
| `@bug <hint>` | One incorrect implementation, with an optional one-line hint on the marker line |
| `@test` | Hidden tests of the submitted implementation |
| `@hints` | One line per hidden test, in order. Leave a blank line to skip a hint. |
| `@syntax <hint>` | One predicate, such as `(IsRecursive f)`, `(IsNotRecursive f)`, `(IsTailRecursive f)` or `(VarApplied f)` |

### Theorem

Use **@theorem** in place of the code sections. You can include
`@lemmas` and give `@points` a single `max=N` setting. See
[Reverse! Reverse!](reverse-reverse.hzt). A file containing `@lemmas`
also requires `@theorem`. The CLI leaves theorem grading to the instructor.

## Review and export

Run `make test` to check that every registered exercise prints back
byte for byte. For code exercises, the tests also submit the solution
with the hidden tests for full credit and check that the tests catch
each bug. A malformed file reports its name and line when loaded.

In an instructor build use 🎓, then hover over the Hazel nut and choose
**File → Export Exercise Module**. This downloads the current exercise
as `.hzt`, including edits. Review the diff before replacing the source.
For submissions and command-line grading see
[INSTRUCTORS.md](../../INSTRUCTORS.md).

Before download, Hazel reloads the proposed file and checks the text and
structure of each editor. If it warns that an edit would change, cancel
and finish the edit before replacing the source. For example, in `[[1]`
the closing bracket can belong to either list. Text alone cannot say
which one. Downloading anyway keeps the text and can lose the pairing
or an expanded fold. It can also reset a probe display or lose a space
that would reappear when filling a hole.
