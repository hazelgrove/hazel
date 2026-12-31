Piping the formatted program to another command must leave diagnostics behind.

  $ printf 'let x = f y in\nx\n' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js format - 2>notes
  let x = f ⧖ y in
  x

Match just the CLI note and allow the parser's explanation to change while
keeping the excerpt on the same line.

  $ sed -n 's/^SLOW PARSE (cli, .* | head: /head: /p' notes
  head: let x = f y in\nx

A submission saved by an older Hazel loads from its backup text. The warning
must stay out of the grades on stdout, which are read as JSON. The id is that
of the Recursive Fibonacci exercise, and "stale" no longer decodes as a zipper.

  $ cat > exercise.sexp <<'EOF'
  > ((cur_exercise 12f5e34d-d211-4332-91e2-815e9e183885)
  >  (exercise_data
  >   ((12f5e34d-d211-4332-91e2-815e9e183885
  >     (PCode
  >      ((editors
  >        ((YourImpl ((zipper stale) (backup_text "let x = 1 in x")))))
  >       (title t) (hidden_bugs ()) (prompt p)
  >       (point_distribution
  >        ((test_validation 1) (mutation_testing 1) (impl_grading 1)))
  >       (required 1) (module_name m) (syntax_tests ())
  >       (hidden_test_hints ())))))))
  > EOF
  $ node -e 'const fs = require("fs");
  > fs.writeFileSync("submission.json", JSON.stringify({
  >   settings: "", explainThisModel: "", scratch: "", tutorial: "",
  >   documentation: "", log: "",
  >   exercise: fs.readFileSync("exercise.sexp", "utf8") }))'
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json submission.json >grades.json 2>notes
  $ node -p 'require("./grades.json")[0].report.overall.join("/")'
  0/4
Neither grader may issue a partial grade when a later exercise is unreadable.
The first answer would warn on evaluation, so only the refusal should appear.

  $ node -e 'const file = require("./submission.json");
  > const data = file.data || file;
  > const bad = "(2f0137e3-672e-47f8-8493-5a593e1959c3 (PDerivation ()))";
  > data.exercise = data.exercise.trimEnd().slice(0, -3) + bad + ")))";
  > require("fs").writeFileSync("mixed.json", JSON.stringify(file))'
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json mixed.json >partial
  Could not read exercise Evaluation Derivation.
  [1]
  $ test ! -s partial
  $ echo unchanged > result
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report mixed.json --output result
  Could not read exercise Evaluation Derivation.
  [1]
  $ cat result
  unchanged

  $ grep '^Warning' notes
  Warning: using backup text! Serialization may be for an older version of Hazel.
