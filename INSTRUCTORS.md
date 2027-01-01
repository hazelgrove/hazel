# Creating a new exercise

Hazel supports three kinds of exercises, captured by the `Exercise.t` sum
type in `src/web/exercises/Exercise.re`. Logic common to all exercise kinds
lives in `Exercise.re`; logic specific to each kind lives in its own
`<Kind>Exercise*.re` / `<Kind>ExerciseMode.re` / `<Kind>Grading.re` modules:

| Constructor  | Kind         | Spec module          | Editor/View module       | Source                                                   |
| ------------ | ------------ | -------------------- | ------------------------ | -------------------------------------------------------- |
| `Code`       | Programming  | `CodeExercise`       | `CodeExerciseMode`       | `.hzt` text in `hazel-programs/exercises/`               |
| `Theorem`    | Proofs       | `TheoremExercise`    | `TheoremExerciseMode`    | `.hzt` text in `hazel-programs/exercises/`               |
| `Derivation` | Derivations  | `DerivationExercise` | `DerivationExerciseMode` | `src/web/exercises/examples/BlankDerivationExercise.ml`  |

Shared grading primitives (`score`, `percentage`, `score_view`, ...) live in
`src/web/exercises/Grading.re`; code-exercise-specific grading (test
validation, mutation testing, syntax checks, impl grading) lives in
`CodeGrading.re`. Batch grade report generation is exposed via the Hazel
CLI (`src/CLI/Grade.re`), which dispatches over each exercise kind and
is invoked by the `grade-json` / `grade-report` subcommands.

## Code and theorem exercises

1. Copy the complete [Double It example](hazel-programs/exercises/README.md)
   into `hazel-programs/exercises/double-it.hzt`. Generate a new ID with
   `python3 -c 'import uuid; print(uuid.uuid4())'` and replace the example's
   `id=` value. Keep it when revising the same exercise. The file format
   guide also covers theorem exercises, required sections and how to
   escape a leading `@`.

2. Add this entry to `sources` in
   `src/web/exercises/settings/ExerciseSettings_base.re` where you want the
   exercise to appear.

   ```reason
   ("double-it.hzt", [%blob "../../double-it.hzt"]),
   ```

3. Run `make dev` from the repository root, then `make serve`. Open
   <http://localhost:8000>, choose **Exercises** from the mode selector
   and use the arrows to find the exercise. Rebuild after changing a file.
   **File → Reset Exercise** discards local edits and reloads the built
   version. A fresh browser profile also starts from the bundled files.

4. To edit in Hazel, turn on Instructor Mode with 🎓 in the top bar.
   Hover over the nut at the top left, then the File icon. Under
   **Developer Export**, choose **Export Exercise Module** to download
   the current `.hzt`. Compare it with your source and copy it back into
   the directory.

5. Run `make test`. It checks the bundled files against the writer's
   output, including blank lines and section order. For a code exercise,
   it checks that the solution together with the hidden tests earns full
   credit and that the hidden tests catch every bug.

## Derivation exercises

Derivation exercises are still OCaml modules: their proof trees have no
text form yet.

1. Copy `src/web/exercises/examples/BlankDerivationExercise.ml` and rename
   it to match your exercise module name, e.g. `Ex_MyNewExercise`. Use the
   `.ml` extension (for technical reasons). Make sure the `module_name`
   field in the file matches your exercise module name (without the
   extension).

2. Add your exercise to the derivation list inside `load` in
   `src/web/exercises/settings/ExerciseSettings_base.re`, leaving
   `exercises_lazy` as `lazy(load(sources))`, e.g.
   ```reason
   let load = sources => {
     let exercises =
       List.map(sources, ~f=((rel, text)) => ExerciseText.of_text(~rel, text))
       @ [Ex_EvaluationDerivation.exercise, Ex_MyNewExercise.exercise];
     ...
   };
   ```

3. Run `make dev`, then `make serve`. Select your exercise and turn on
   Instructor Mode.

4. When satisfied, click the "Export Exercise Module" button in the File
   menu. This downloads a replacement for your `.ml` file that you can drop
   in to replace the stub in the blank template.

5. Compile and run again; your exercise will load in the state you exported.
   Keep iterating until the exercise is ready.

The exported module is a plain `Zipper.t` literal, so it is tied to the
current zipper datatype; the shipped derivations are instead stored as
`PersistentZipper` literals (sexp plus backup text) that survive datatype
changes. See `src/web/exercises/examples/A-Guide-To-Zipper-Transitions.md`
for converting between the two.

# Building

`make dev` and `make release` enable the instructor toggle.
`make dev-student` and `make release-student` omit it.
`make serve` serves the last build on port 8000.

# Generating Grade Reports (for Gradescope, etc.)

In student view, fill in the tests and implementation, then choose
**File → Export Submission**. The downloaded `haz3l-demo.json` contains
work across exercises. Grade it from the repository root with the same
exercises registered and the same IDs.

```bash
./hazel grade-report ~/Downloads/haz3l-demo.json
```

For Double It, submitting `test twice(3) == 6 end` and `n + n` earns
4/4 in its section. The total also includes the other exercises.
Theorems require manual grading. A `SLOW PARSE` message on stderr
reports a parser fallback and stays out of the report.

The [CLI](src/CLI/README.md) supports two report formats.

- `./hazel grade-json <submission.json> --output <out.json>` — writes the
  raw grading data as JSON (one section per exercise, each with `name`,
  `summary`, and `overall` = `[earned, max]`).
- `./hazel grade-report <submission.json> --output <out.txt>` — writes a
  human-readable text report with per-exercise summaries and a total at
  the bottom.

Omit `--output` to write to stdout instead.
