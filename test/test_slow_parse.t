Piping the formatted program to another command must leave diagnostics behind.

  $ printf 'let x = f y in\nx\n' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js format - 2>notes
  let x = f ⧖ y in
  x

Match just the CLI note and allow the parser's explanation to change while
keeping the excerpt on the same line.

  $ sed -n 's/^SLOW PARSE (cli, .* | head: /head: /p' notes
  head: let x = f y in\nx

A current submission with an unreadable zipper loads from its backup text. The warning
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
  > const exercise = fs.readFileSync("exercise.sexp", "utf8");
  > const data = {settings: "", explainThisModel: "", scratch: "", tutorial: "",
  >   documentation: "", configuration: "", log: "", exercise};
  > const write = (name, value) => fs.writeFileSync(name, JSON.stringify(value));
  > write("old.json", data);
  > write("wrong.json", {format: 0, data});
  > write("old-exercise.json", {format: 1, data});
  > data.exercise = "((format 1)(data " + exercise + "))";
  > write("submission.json", {format: 1, data})'
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json submission.json >grades.json 2>notes
  $ node -p 'require("./grades.json")[0].report.overall.join("/")'
  0/4
  $ grep '^Warning' notes
  Warning: using backup text! Serialization may be for an older version of Hazel.

Both grading commands must refuse old formats before opening the output.

  $ echo untouched > report
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json old.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report wrong.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json old-exercise.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ cat report
  untouched
